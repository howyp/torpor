package net.andimiller.torpor.source

import io.circe.ACursor
import net.andimiller.torpor.core.Value

/** Fragments as a client with one fragment for each component writes them: spread into each other, spread more than one
  * time, and with the same field in more than one of them. The batches must not depend on how the query is cut into
  * fragments.
  */
final class FragmentSpreadsSuite extends munit.CatsEffectSuite {
  import Fleet.*

  private def keys(cursor: ACursor): List[String] = cursor.keys.map(_.toList).getOrElse(Nil)

  private def firstTruck(data: ACursor): ACursor = data.downField("depots").downArray.downField("trucks").downArray

  private def oneCallEach(calls: Calls) =
    for {
      trucks  <- calls.of("trucks")
      drivers <- calls.of("driver")
    } yield assertEquals((trucks.size, drivers.size), (1, 1))

  test("fragments three deep, each through a keyed field") {
    run("""
      { depots { ...Yard } }
      fragment Yard on Depot { name trucks { ...Row } }
      fragment Row on Truck { plate driver { ...Badge } }
      fragment Badge on Driver { name }
      """).flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)
      val truck = firstTruck(response.data.hcursor)
      assertEquals(truck.get[String]("plate").toOption, Some("PLATE-1"))
      assertEquals(truck.downField("driver").get[String]("name").toOption, Some("Driver 2"))
      oneCallEach(calls)
    }
  }

  test("one field in two fragments with different selections is one node with both selections") {
    run("""
      { depots { ...Ids ...Plates } }
      fragment Ids on Depot { trucks { id } }
      fragment Plates on Depot { trucks { plate driver { id } } }
      """).flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(keys(firstTruck(response.data.hcursor)), List("id", "plate", "driver"))
      oneCallEach(calls)
    }
  }

  test("one field in the query and in a fragment is one node with both selections") {
    run("""
      { depots { trucks { driver { id } } ...Names } }
      fragment Names on Depot { trucks { driver { name } } }
      """).flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(keys(firstTruck(response.data.hcursor).downField("driver")), List("id", "name"))
      oneCallEach(calls)
    }
  }

  test("one fragment spread under two aliases") {
    run("""
      { a: truck(id: "t1") { ...Plate } b: truck(id: "t2") { ...Plate } }
      fragment Plate on Truck { plate }
      """).map { case (response, _) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(response.data.hcursor.downField("a").get[String]("plate").toOption, Some("PLATE-1"))
      assertEquals(response.data.hcursor.downField("b").get[String]("plate").toOption, Some("PLATE-2"))
    }
  }

  private val optional = """
    query($full: Boolean!) { truck(id: "t1") { id ...Full @include(if: $full) } }
    fragment Full on Truck { plate driver { name } }
    """

  test("a fragment spread under @include with a variable that is false adds no field, and its node does not run") {
    run(optional, Map("full" -> Value.BooleanValue(false))).flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(keys(response.data.hcursor.downField("truck")), List("id"))
      calls.of("driver").map(assertEquals(_, Nil))
    }
  }

  test("a fragment spread under @include with a variable that is true adds its fields") {
    run(optional, Map("full" -> Value.BooleanValue(true))).map { case (response, _) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(keys(response.data.hcursor.downField("truck")), List("id", "plate", "driver"))
    }
  }

  test("an inline fragment with no type condition, under @skip, adds no field") {
    run("""{ truck(id: "t1") { id ... @skip(if: true) { plate } } }""").map { case (response, _) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(keys(response.data.hcursor.downField("truck")), List("id"))
    }
  }

  test("a fragment on an interface, spread inside the types that implement it") {
    run("""
      { depots { ...Ident trucks { ...Ident } } }
      fragment Ident on Asset { id }
      """).map { case (response, _) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(response.data.hcursor.downField("depots").downArray.get[String]("id").toOption, Some("d1"))
      assertEquals(firstTruck(response.data.hcursor).get[String]("id").toOption, Some("t1"))
    }
  }
}
