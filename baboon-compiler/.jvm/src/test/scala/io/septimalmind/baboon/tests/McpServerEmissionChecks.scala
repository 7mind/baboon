package io.septimalmind.baboon.tests

import org.scalatest.Assertion
import org.scalatest.Assertions.*

object McpServerEmissionChecks {
  private val expectedToolNames = List(
    "McpTools_listCollections",
    "McpTools_submitComposite",
    "McpTools_processShape",
    "McpTools_pagePoints",
    "McpTools_ping",
  )

  def assertToolsInDeclarationOrder(server: String, probe: String => String): Assertion = {
    expectedToolNames.foreach(n => assert(server.contains(probe(n)), s"tool name $n missing:\n$server"))
    val nameOrder = expectedToolNames.map(n => server.indexOf(probe(n)))
    assert(nameOrder == nameOrder.sorted && nameOrder.forall(_ >= 0), s"tool names not in declaration order: $nameOrder")
  }
}
