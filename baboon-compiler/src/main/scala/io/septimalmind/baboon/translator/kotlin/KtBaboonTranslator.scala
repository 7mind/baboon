package io.septimalmind.baboon.translator.kotlin

import distage.Subcontext
import io.septimalmind.baboon.CompilerProduct
import io.septimalmind.baboon.CompilerTarget.KtTarget
import io.septimalmind.baboon.parser.model.issues.{BaboonIssue, TranslationIssue}
import io.septimalmind.baboon.translator.kotlin.KtTypes.*
import io.septimalmind.baboon.translator.kotlin.KtValue.KtPackageId
import io.septimalmind.baboon.translator.{BaboonAbstractTranslator, EvolutionMetadataPlan, McpServerGeneratorHook, OutputFile, Sources}
import io.septimalmind.baboon.typer.model.*
import izumi.functional.bio.{Error2, F}
import izumi.fundamentals.collections.IzCollections.*
import izumi.fundamentals.collections.nonempty.NEList
import io.septimalmind.baboon.translator.{BaboonRuntimeResources, DomainProductTranslator}
import izumi.fundamentals.platform.strings.TextTree
import izumi.fundamentals.platform.strings.TextTree.*
import izumi.fundamentals.platform.functional.Identity

class KtBaboonTranslator[F[+_, +_]: Error2](
  trans: KtTypeTranslator,
  convTransFac: KtConversionTranslator.Factory[F],
  defnTranslator: Subcontext[Identity, KtDefnTranslator[F]],
  target: KtTarget,
  ktTreeTools: KtTreeTools,
  ktFiles: KtFileTools,
  mcpHook: McpServerGeneratorHook[F],
) extends BaboonAbstractTranslator[F] {

  type Out[T] = F[NEList[BaboonIssue], T]

  override def translate(family: BaboonFamily): F[NEList[BaboonIssue], Sources] = {
    for {
      translated <- translateFamily(family)
      facades    <- translateFacades(family)
      runtime    <- sharedRuntime()
      fixture    <- sharedFixture()
      rendered = (translated ++ facades ++ runtime ++ fixture).map {
        o =>
          val content = renderTree(o)
          (o.path, OutputFile(content, o.product))
      }
      unique  <- F.fromEither(rendered.toUniqueMap(c => BaboonIssue.of(TranslationIssue.NonUniqueOutputFiles(c))))
      mcpSrcs <- if (target.language.generateMcpServer) mcpHook.generateMcpServer(family) else F.pure(Sources(Map.empty))
    } yield {
      Sources(unique ++ mcpSrcs.files)
    }
  }

  private def translateFamily(
    family: BaboonFamily
  ): Out[List[KtDefnTranslator.Output]] = {
    F.flatSequenceAccumErrors {
      family.domains.iterator.map { case (_, lineage) => translateLineage(lineage) }.toList
    }
  }

  private def translateLineage(
    lineage: BaboonLineage
  ): Out[List[KtDefnTranslator.Output]] = {
    F.flatSequenceAccumErrors {
      lineage.versions.iterator.map { case (_, domain) => translateDomain(domain, lineage) }.toList
    }
  }

  private def translateFacades(
    family: BaboonFamily
  ): Out[List[KtDefnTranslator.Output]] = {
    if (target.language.generateDomainFacade && target.output.products.contains(CompilerProduct.Conversion)) {
      F.flatSequenceAccumErrors {
        family.domains.iterator.map { case (_, lineage) => generateDomainFacade(lineage) }.toList
      }
    } else {
      F.pure(List.empty)
    }
  }

  private def generateDomainFacade(lineage: BaboonLineage): Out[List[KtDefnTranslator.Output]] = {
    val domainIdStr  = lineage.pkg.path.mkString(".")
    val classNameStr = "Domain" + lineage.pkg.path.toList.map(s => s.head.toUpper + s.tail).mkString + "Facade"
    val lineagePkg   = KtPackageId(lineage.pkg.path.map(_.toLowerCase))

    val registerCalls = lineage.versions.toSeq.sortBy(_._1).map {
      case (version, domain) =>
        val verPkg     = trans.toKtPkg(domain.id, version, lineage.evolution)
        val verStr     = version.v.toString
        val codecsJson = KtValue.KtType(verPkg, "BaboonCodecsJson")
        val codecsUeba = KtValue.KtType(verPkg, "BaboonCodecsUeba")
        val metadata   = KtValue.KtType(verPkg, "BaboonMetadata")
        val hasMeta    = target.language.writeEvolutionDict
        val hasJson    = target.language.generateJsonCodecs
        (hasJson, hasMeta) match {
          case (true, true) =>
            q"""register(
               |  $baboonDomainVersion("$domainIdStr", "$verStr"),
               |  { $codecsJson },
               |  { $codecsUeba },
               |  { $metadata },
               |)""".stripMargin
          case (true, false) =>
            q"""register(
               |  $baboonDomainVersion("$domainIdStr", "$verStr"),
               |  { $codecsJson },
               |  { $codecsUeba },
               |)""".stripMargin
          case (false, true) =>
            q"""registerBin(
               |  $baboonDomainVersion("$domainIdStr", "$verStr"),
               |  { $codecsUeba },
               |  { $metadata },
               |)""".stripMargin
          case (false, false) =>
            q"""registerBin(
               |  $baboonDomainVersion("$domainIdStr", "$verStr"),
               |  { $codecsUeba },
               |)""".stripMargin
        }
    }

    val facadeTree =
      q"""class $classNameStr : $baboonCodecsFacade() {
         |  init {
         |    ${registerCalls.joinN().shift(4).trim}
         |  }
         |}""".stripMargin

    val tree = ktTreeTools.inPkg(lineagePkg.parts.toSeq, facadeTree)
    val output = KtDefnTranslator.Output(
      s"${lineage.pkg.path.map(_.toLowerCase).mkString("/")}/$classNameStr.kt",
      tree,
      lineagePkg,
      CompilerProduct.Conversion,
    )

    F.pure(List(output))
  }

  private def translateProduct(
    domain: Domain,
    p: CompilerProduct,
    translate: DomainMember.User => F[NEList[BaboonIssue], List[KtDefnTranslator.Output]],
  ): F[NEList[BaboonIssue], List[KtDefnTranslator.Output]] =
    DomainProductTranslator.translate(domain, target.output.products, p, translate)

  private def translateDomain(domain: Domain, lineage: BaboonLineage): Out[List[KtDefnTranslator.Output]] = {
    val evo = lineage.evolution
    defnTranslator.provide(domain).provide(evo).produce().use {
      defnTranslator =>
        for {
          defnSources     <- translateProduct(domain, CompilerProduct.Definition, defnTranslator.translate)
          fixturesSources <- translateProduct(domain, CompilerProduct.Fixture, defnTranslator.translateFixtures)
          testsSources    <- translateProduct(domain, CompilerProduct.Test, defnTranslator.translateTests)
          serviceRt       <- defnTranslator.translateServiceRt()

          conversionSources <- {
            if (target.output.products.contains(CompilerProduct.Conversion)) {
              val evosToCurrent = evo.diffs.keySet.filter(_.to == domain.version)
              generateConversions(domain, lineage, evosToCurrent, defnSources)
            } else {
              F.pure(List.empty)
            }
          }
          meta <- {
            if (target.language.writeEvolutionDict) {
              generateMeta(domain, lineage)
            } else {
              F.pure(List.empty)
            }
          }
        } yield {
          defnSources ++
          conversionSources ++
          fixturesSources ++
          testsSources ++
          serviceRt ++
          meta
        }
    }
  }

  private def generateMeta(domain: Domain, lineage: BaboonLineage): Out[List[KtDefnTranslator.Output]] = {
    val basename = ktFiles.basename(domain, lineage.evolution)
    val pkg      = trans.toKtPkg(domain.id, domain.version, lineage.evolution)

    val metadata = EvolutionMetadataPlan(lineage.evolution, domain.version)
    val entries  = metadata.sameIn.map {
      case EvolutionMetadataPlan.SameIn(tid, versions) =>
        q"""unmodified["${tid.toString}"] = listOf(${versions.map(s => q"\"$s\"").join(", ")})"""
    }

    val forwardEntries = metadata.forwardReadable.map {
      case EvolutionMetadataPlan.ForwardReadable(tid, readers) =>
        val pairs = readers.map { case EvolutionMetadataPlan.ReaderVersion(v, tier) => s""""$v" to "$tier"""" }.mkString(", ")
        q"""forwardReadable["${tid.toString}"] = mapOf($pairs)"""
    }

    val metaTree =
      q"""object BaboonMetadata : $baboonMeta {
         |  private val unmodified = mutableMapOf<String, List<String>>()
         |  private val forwardReadable = mutableMapOf<String, Map<String, String>>()
         |
         |  init {
         |    ${entries.joinN().shift(4).trim}
         |    ${forwardEntries.joinN().shift(4).trim}
         |  }
         |
         |  override fun sameInVersions(typeId: String): List<String> {
         |    return unmodified[typeId] ?: emptyList()
         |  }
         |
         |  override fun forwardReadableVersions(typeId: String): Map<String, String> {
         |    return forwardReadable[typeId] ?: emptyMap()
         |  }
         |}""".stripMargin

    val meta       = ktTreeTools.inPkg(pkg.parts.toSeq, metaTree)
    val metaOutput = KtDefnTranslator.Output(s"$basename/BaboonMetadata.kt", meta, pkg, CompilerProduct.Definition)

    F.pure(List(metaOutput))
  }

  private def sharedFixture(): Out[List[KtDefnTranslator.Output]] = {
    if (target.output.products.contains(CompilerProduct.FixtureRuntime)) {
      val rtDir = if (target.language.multiplatform) "baboon-runtime/kotlin-kmp" else "baboon-runtime/kotlin"
      F.pure(
        List(
          KtDefnTranslator.Output(
            "BaboonFixtureShared.kt",
            TextTree.text(BaboonRuntimeResources.read(s"$rtDir/BaboonFixtureShared.kt")),
            KtTypes.baboonFixturePkg,
            CompilerProduct.FixtureRuntime,
            doNotModify = true,
          )
        )
      )
    } else F.pure(Nil)
  }

  private def renderTree(o: KtDefnTranslator.Output): String = {
    val rendered = o.tree.mapRender {
      case t: KtValue.KtTypeName => t.name
      case t: KtValue.KtType if !t.fq =>
        if (o.pkg == t.pkg || !t.pkg.parts.startsWith(o.pkg.parts)) {
          t.name
        } else {
          (t.pkg.parts :+ t.name).mkString(".")
        }
      case t: KtValue.KtType => (t.pkg.parts :+ t.name).mkString(".")
    }

    if (o.doNotModify) {
      rendered
    } else {
      val usedTypes = o.tree.values.collect { case t: KtValue.KtType => t }.distinct
        .filterNot(_.predef)
        .filterNot(_.fq)
        .filterNot(_.pkg == o.pkg)
        .filterNot(t => t.pkg.parts.startsWith(o.pkg.parts))
        .sortBy(_.toString)

      val needsUuidOptIn = target.language.multiplatform && {
        val kotlinUuidPkg = parseKtPkg("kotlin.uuid")
        o.tree.values.collect { case t: KtValue.KtType => t }.exists(_.pkg == kotlinUuidPkg)
      }
      val fileAnnotations = if (needsUuidOptIn) "@file:OptIn(kotlin.uuid.ExperimentalUuidApi::class)\n\n" else ""

      val kotlinxJsonExtImports = if (usedTypes.exists(_.pkg == kotlinxJsonPkg)) {
        List(
          "import kotlinx.serialization.json.jsonObject",
          "import kotlinx.serialization.json.jsonPrimitive",
          "import kotlinx.serialization.json.jsonArray",
          "import kotlinx.serialization.json.boolean",
          "import kotlinx.serialization.json.int",
          "import kotlinx.serialization.json.long",
          "import kotlinx.serialization.json.float",
          "import kotlinx.serialization.json.double",
        )
      } else Nil

      val importLines = usedTypes.map {
        p =>
          val importName = if (p.name.contains('.')) p.name.split('.').head else p.name
          s"import ${p.pkg.parts.mkString(".")}.$importName"
      }.distinct ++ kotlinxJsonExtImports

      if (importLines.isEmpty && fileAnnotations.isEmpty) {
        rendered
      } else {
        val importsBlock = if (importLines.nonEmpty) importLines.mkString("\n") else ""
        val lines        = rendered.split("\n", 2)
        if (lines.length == 2 && lines(0).startsWith("package ")) {
          val importsPart = if (importsBlock.nonEmpty) s"\n\n$importsBlock" else ""
          s"$fileAnnotations${lines(0)}$importsPart\n\n${lines(1).stripLeading()}"
        } else {
          val importsPart = if (importsBlock.nonEmpty) s"$importsBlock\n\n" else ""
          s"$fileAnnotations$importsPart$rendered"
        }
      }
    }
  }

  private def sharedRuntime(): Out[List[KtDefnTranslator.Output]] = {
    def rt(path: String, resource: String, preprocessResource: String => String = identity): KtDefnTranslator.Output = {
      KtDefnTranslator.Output(
        path,
        TextTree.text(preprocessResource(BaboonRuntimeResources.read(resource))),
        KtTypes.baboonRuntimePkg,
        CompilerProduct.Runtime,
        doNotModify = true,
      )
    }
    if (target.output.products.contains(CompilerProduct.Runtime)) {
      val jsonEnabled = target.language.generateJsonCodecs

      def stripJsonSections(content: String): String = {
        if (jsonEnabled) content
        else {
          var inJsonSection = false
          content.linesIterator.flatMap {
            line =>
              if (line.trim == "// @baboon:json-start") { inJsonSection = true; None }
              else if (line.trim == "// @baboon:json-end") { inJsonSection = false; None }
              else if (inJsonSection) None
              else Some(line)
          }.mkString("\n")
        }
      }

      val rtDir = if (target.language.multiplatform) "baboon-runtime/kotlin-kmp" else "baboon-runtime/kotlin"

      val baseFiles = List(
        rt("BaboonAnyBinCodec.kt", s"$rtDir/BaboonAnyBinCodec.kt", stripJsonSections),
        rt("BaboonAnyOpaque.kt", s"$rtDir/BaboonAnyOpaque.kt", stripJsonSections),
        rt("BaboonByteString.kt", s"$rtDir/BaboonByteString.kt"),
        rt("BaboonCodecs.kt", s"$rtDir/BaboonCodecs.kt", stripJsonSections),
        rt("BaboonCodecsFacade.kt", s"$rtDir/BaboonCodecsFacade.kt", stripJsonSections),
        rt("BaboonCodecVersionSelection.kt", "baboon-runtime/kotlin-common/BaboonCodecVersionSelection.kt"),
        rt("BaboonConversions.kt", s"$rtDir/BaboonConversions.kt"),
        rt("BaboonEither.kt", "baboon-runtime/kotlin-common/BaboonEither.kt"),
        rt("BaboonExceptions.kt", "baboon-runtime/kotlin-common/BaboonExceptions.kt"),
        rt("BaboonIdentifierRepr.kt", s"$rtDir/BaboonIdentifierRepr.kt"),
        rt("BaboonRuntimeShared.kt", s"$rtDir/BaboonRuntimeShared.kt"),
        rt("BaboonServiceWiring.kt", "baboon-runtime/kotlin-common/BaboonServiceWiring.kt"),
        rt("BaboonTools.kt", s"$rtDir/BaboonTools.kt"),
        rt("BaboonTimeFormats.kt", s"$rtDir/BaboonTimeFormats.kt"),
      )

      val kmpExtraFiles = if (target.language.multiplatform) {
        List(
          rt("BaboonDecimal.kt", s"$rtDir/BaboonDecimal.kt"),
          rt("BaboonOffsetDateTime.kt", s"$rtDir/BaboonOffsetDateTime.kt"),
        )
      } else Nil

      val jsonFiles = if (jsonEnabled) {
        List(
          rt("BaboonAnyJsonCodec.kt", "baboon-runtime/kotlin-common/BaboonAnyJsonCodec.kt"),
          rt("BaboonJsonDecode.kt", "baboon-runtime/kotlin-common/BaboonJsonDecode.kt"),
        )
      } else Nil

      F.pure(baseFiles ++ kmpExtraFiles ++ jsonFiles)
    } else {
      F.pure(List.empty)
    }
  }

  private def generateConversions(
    domain: Domain,
    lineage: BaboonLineage,
    toCurrent: Set[EvolutionStep],
    defnOut: List[KtDefnTranslator.Output],
  ): Out[List[KtDefnTranslator.Output]] = {
    val pkg = trans.toKtPkg(domain.id, domain.version, lineage.evolution)

    for {
      convs <-
        F.flatSequenceAccumErrors {
          lineage.evolution.rules
            .filter(kv => toCurrent.contains(kv._1))
            .map {
              case (srcVer, rules) =>
                convTransFac(
                  pkg    = pkg,
                  srcDom = lineage.versions(srcVer.from),
                  domain = domain,
                  rules  = rules,
                  evo    = lineage.evolution,
                ).makeConvs
            }
        }
    } yield {
      val conversionRegs = convs.flatMap(_.reg.iterator.toSeq).toSeq
      val missing        = convs.flatMap(_.missing.iterator.toSeq).toSeq

      val traitSuppress   = if (missing.nonEmpty) "@Suppress(\"DEPRECATION\") " else ""
      val classSuppress   = if (conversionRegs.nonEmpty) "@Suppress(\"DEPRECATION\") " else ""
      val isLatestVersion = domain.version == lineage.evolution.latest
      val codecSuppress   = if (!isLatestVersion) "@Suppress(\"DEPRECATION\") " else ""
      val converter =
        q"""${traitSuppress}interface RequiredConversions {
           |    ${missing.joinN().shift(4).trim}
           |}
           |
           |${classSuppress}class BaboonConversions(private val required: RequiredConversions) : $baboonAbstractConversions() {
           |    init {
           |      ${conversionRegs.joinN().shift(6).trim}
           |    }
           |
           |    override val versionsFrom: List<String> = listOf(${toCurrent.map(_.from.v.toString).map(v => s"\"$v\"").mkString(", ")})
           |    override val versionTo: String = "${domain.version.v.toString}"
           |}""".stripMargin

      import izumi.fundamentals.collections.IzCollections.*
      val regsMap =
        defnOut.flatMap(_.codecReg).toMultimap.view.mapValues(_.flatten).toMap.filter { case (codecId, _) => codecId != "Json" || target.language.generateJsonCodecs }

      val codecs = regsMap.map {
        case (codecId, regs) =>
          q"""${codecSuppress}object BaboonCodecs${codecId.capitalize} : ${abstractBaboonCodec(codecId)}() {
             |  init {
             |    ${regs.toList.map(c => q"register($c)").joinN().shift(4).trim}
             |  }
             |}""".stripMargin
      }.toList.joinNN()

      val basename = ktFiles.basename(domain, lineage.evolution)

      val runtimeSource = Seq(converter, codecs).joinNN()
      val runtime       = ktTreeTools.inPkg(pkg.parts.toSeq, runtimeSource)
      val runtimeOutput = KtDefnTranslator.Output(
        s"$basename/BaboonRuntime.kt",
        runtime,
        pkg,
        CompilerProduct.Conversion,
      )

      val convertersOutput = convs.map {
        conv =>
          KtDefnTranslator.Output(
            s"$basename/${conv.fname}",
            conv.conv,
            pkg,
            CompilerProduct.Conversion,
          )
      }

      List(runtimeOutput) ++ convertersOutput
    }
  }
}

object KtBaboonTranslator {
  case class RenderedConversion(
    fname: String,
    conv: TextTree[KtValue],
    reg: Option[TextTree[KtValue]],
    missing: Option[TextTree[KtValue]],
  )
}
