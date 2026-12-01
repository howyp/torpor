package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.{IO, Ref, Resource}
import net.andimiller.torpor.core.{FieldCoordinate, HookError, Hooks}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

import scala.concurrent.duration.FiniteDuration

object HooksFixture {

  val sdl = schema.definition("""
    type Item { id: ID! }
    type Detail { id: ID! secret: String! }
    extend type Item { detail: Detail }
    extend type Query { items: [Item!]! boom: String }
    """)

  final case class Item(id: String)
  final case class Detail(id: String, secret: String)

  val torpor: Torpor[IO] = Torpor[IO](
    Source[IO]("items", sdl)(
      (
        resolver.root[IO](sdl.Query.items)(_ => IO.pure(List(Item("a"), Item("b")))),
        resolver.root[IO](sdl.Query.boom)(_ => IO.raiseError[Option[String]](new RuntimeException("password hunter2"))),
        resolver
          .field[IO](sdl.Item.detail)
          .key((item: Item) => item.id)
          .batch((_, keys: NonEmptyList[String]) => IO.pure(keys.toList.map(id => id -> Detail(id, "secret")).toMap))
      )
    )
  )
}

/** The hooks observe each node and each query. The error mapper decides what a client reads. */
final class HooksSuite extends munit.CatsEffectSuite {
  import HooksFixture.*

  test("the error mapper sees the throwable and chooses the message for the client") {
    val mapped = torpor.withErrors { (coordinate, throwable) =>
      IO.pure(HookError(s"${coordinate.render} failed: ${throwable.getMessage}", "CUSTOM"))
    }
    Run(mapped, "{ boom }").map { response =>
      assertEquals(response.errors.toList.map(_.code), List("CUSTOM"))
      assertEquals(response.errors.toList.map(_.message), List("Query.boom failed: password hunter2"))
    }
  }

  test("without an error mapper, the message of a failure is hidden") {
    Run(torpor, "{ boom }").map { response =>
      assertEquals(response.errors.toList.map(_.message), List("internal error"))
    }
  }

  test("onNode reports each node one time, and onQuery reports the query one time") {
    for {
      nodes   <- Ref.of[IO, List[(FieldCoordinate, Int)]](Nil)
      queries <- Ref.of[IO, List[String]](Nil)
      hooks    = new Hooks[IO] {
                   override def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration) =
                     nodes.update(_ :+ (coordinate -> level))
                   override def onQuery(text: String, elapsed: FiniteDuration)                           = queries.update(_ :+ text)
                 }
      _       <- Run(torpor.withHooks(hooks), "{ items { detail { id } } }")
      seen    <- nodes.get
      asked   <- queries.get
    } yield {
      assertEquals(asked, List("{ items { detail { id } } }"))
      assertEquals(
        seen.sortBy(_._2),
        List(FieldCoordinate("Query", "items") -> 1, FieldCoordinate("Item", "detail") -> 2)
      )
    }
  }

  test("a span is open while its node runs, and is closed after it") {
    for {
      events <- Ref.of[IO, List[String]](Nil)
      hooks   = new Hooks[IO] {
                  override def nodeSpan(coordinate: FieldCoordinate, level: Int)                        =
                    Resource.make(events.update(_ :+ s"open ${coordinate.render}"))(_ =>
                      events.update(_ :+ s"close ${coordinate.render}")
                    )
                  override def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration) =
                    events.update(_ :+ s"ran ${coordinate.render}")
                }
      _      <- Run(torpor.withHooks(hooks), "{ items { id } }")
      seen   <- events.get
    } yield assertEquals(seen, List("open Query.items", "ran Query.items", "close Query.items"))
  }

  test("a node that fails is reported also, and its span is closed") {
    for {
      events <- Ref.of[IO, List[String]](Nil)
      hooks   = new Hooks[IO] {
                  override def nodeSpan(coordinate: FieldCoordinate, level: Int)                        =
                    Resource.make(IO.unit)(_ => events.update(_ :+ s"close ${coordinate.render}"))
                  override def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration) =
                    events.update(_ :+ s"ran ${coordinate.render}")
                }
      _      <- Run(torpor.withHooks(hooks), "{ boom }")
      seen   <- events.get
    } yield assertEquals(seen, List("ran Query.boom", "close Query.boom"))
  }

  test("two sets of hooks compose: each one sees each event") {
    def counting(count: Ref[IO, Int]) = new Hooks[IO] {
      override def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration) = count.update(_ + 1)
      override def onQuery(text: String, elapsed: FiniteDuration)                           = count.update(_ + 10)
    }
    for {
      first  <- Ref.of[IO, Int](0)
      second <- Ref.of[IO, Int](0)
      _      <- Run(torpor.withHooks(counting(first).compose(counting(second))), "{ items { detail { id } } }")
      a      <- first.get
      b      <- second.get
    } yield {
      assertEquals(a, 12)
      assertEquals(b, 12)
    }
  }

  test("an introspection query is reported as a query, and runs no node") {
    for {
      nodes    <- Ref.of[IO, Int](0)
      queries  <- Ref.of[IO, Int](0)
      hooks     = new Hooks[IO] {
                    override def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration) =
                      nodes.update(_ + 1)
                    override def onQuery(text: String, elapsed: FiniteDuration)                           = queries.update(_ + 1)
                  }
      response <- Run(torpor.withHooks(hooks), "{ __schema { queryType { name } } }")
      ran      <- nodes.get
      asked    <- queries.get
    } yield {
      assertEquals(
        response.data.hcursor.downField("__schema").downField("queryType").get[String]("name").toOption,
        Some("Query")
      )
      assertEquals(ran, 0)
      assertEquals(asked, 1)
    }
  }
}
