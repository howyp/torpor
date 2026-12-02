package net.andimiller.torpor.conformance.differential

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import org.scalacheck.Gen
import org.scalacheck.rng.Seed

/** Torpor against a reference. The generator makes queries from the schema of the gallery. Each query runs on Torpor
  * and on a plain Sangria schema with the same data, and the two responses must be the same: the same data, with the
  * fields in the same order, and an error at the same paths.
  *
  * A query is made from a seed, so a failure names the seed that makes it again.
  */
final class DifferentialSuite extends munit.CatsEffectSuite {

  // Each shape that is off here has a test of its own below.
  private val generator = new QueryGen(
    Gallery.torpor.schema,
    values = Map("id" -> (Gallery.roomIds ++ Gallery.exhibitIds), "ids" -> Gallery.artistIds),
    shapes = QueryGen.Shapes(
      bareFragments = false,
      typenameInFragments = false,
      fragmentsThatCannotApply = false,
      emptySelections = false,
      oneKeyUnderTwoConditions = false
    )
  )

  private def requestOf(seed: Long): Request =
    generator.request
      .apply(Gen.Parameters.default.withSize(20), Seed(seed))
      .getOrElse(fail(s"the generator made no query for seed $seed"))

  private def torpor(request: Request): IO[Either[String, Answer]] =
    Gallery.torpor.query(request.query, None, request.variables) match {
      case Left(refused)   => IO.pure(Left(refused.render.mkString("; ")))
      case Right(response) =>
        response.map { r =>
          val paths =
            r.errors.toList.map(e => Json.fromValues(e.toJson.hcursor.downField("path").values.toList.flatten).noSpaces)
          Right(Answer(r.data, paths.sorted, r.errors.toList.map(_.message).distinct))
        }
    }

  /** Where the null of each error is in the data: the longest start of the path of the error that the data has.
    *
    * The two servers must have an error for each such null, and Torpor must have each error of the reference. Torpor
    * can have more: the errors below a value that another error made null. The specification lets a server give them or
    * leave them out.
    */
  private def landings(answer: Answer): Set[String] =
    answer.errorPaths.map { path =>
      val segments    = io.circe.parser.parse(path).toOption.flatMap(_.asArray).getOrElse(Vector.empty)
      val (_, landed) = segments.foldLeft((Option(answer.data), Vector.empty[Json])) {
        case ((Some(value), reached), segment) if !value.isNull =>
          val next = segment.asString
            .flatMap(key => value.hcursor.downField(key).focus)
            .orElse(segment.asNumber.flatMap(_.toInt).flatMap(index => value.hcursor.downN(index).focus))
          (next, reached :+ segment)
        case ((_, reached), _)                                  => (None, reached)
      }
      Json.fromValues(landed).noSpaces
    }.toSet

  /** What is different, or `None`. */
  private def difference(seed: Long): IO[Option[String]] = difference(s"seed $seed", requestOf(seed))

  private def difference(name: String, request: Request): IO[Option[String]] =
    (torpor(request), Reference.run(request)).mapN {
      case (Left(_), Left(_)) => None
      case (Right(ours), Right(theirs))
          if ours.data.noSpaces == theirs.data.noSpaces && landings(ours) == landings(theirs) && theirs.errorPaths.toSet
            .subsetOf(ours.errorPaths.toSet) =>
        None
      case (ours, theirs)     =>
        def show(answer: Either[String, Answer]) = answer.fold(
          "refused: " + _,
          a => s"${a.data.noSpaces}\n    errors at ${a.errorPaths.mkString(" ")} ${a.messages.mkString(" | ")}"
        )
        Some(s"""$name
          |  ${request.query.replace("\n", "\n  ")}
          |  variables: ${request.variables}
          |  torpor:    ${show(ours)}
          |  reference: ${show(theirs)}""".stripMargin)
    }

  private def same(query: String) =
    difference("this query", Request(query, Map.empty)).map(different =>
      assert(different.isEmpty, different.getOrElse(""))
    )

  private def check(seeds: Range) =
    seeds.toList.traverse(seed => difference(seed.toLong)).map(_.flatten).map { differences =>
      val shortest = differences.sortBy(_.length).take(4).mkString("\n")
      assert(differences.isEmpty, s"${differences.size} of ${seeds.size} queries differ. The shortest are\n$shortest")
    }

  test("the generator makes queries that the schema accepts") {
    val refused = (1 to 500).toList.flatMap { seed =>
      val request = requestOf(seed)
      Gallery.torpor.plan(request.query, None, request.variables).left.toOption.map(seed -> _.render.mkString("; "))
    }
    val reasons = refused.groupBy(_._2.replaceAll("^query:\\d+:\\d+: ", "").take(90)).toList.sortBy(-_._2.size).map {
      case (reason, seeds) => s"${seeds.size} x $reason (seed ${seeds.head._1})"
    }
    assert(refused.size <= 25, s"${refused.size} of 500 queries are refused\n${reasons.mkString("\n")}")
  }

  test("2 000 generated queries have the response of the reference") {
    check(1 to 2000)
  }

  // ---- the shapes that the generator leaves out ----

  test("__typename in a fragment on one member of a union is written for that member only".fail) {
    same("{ featured { ... on Painting { __typename } } }")
  }

  test("an inline fragment with no type condition, in a field that is a list".fail) {
    same("{ rooms { ... { id } } }")
  }

  test("an inline fragment with no type condition, in a field that is non-null") {
    same("""{ room(id: "r1") { curator { ... { id } } } }""")
  }

  test("an inline fragment with no type condition, in a field that is nullable") {
    same("""{ room(id: "r1") { ... { id } } }""")
  }

  test("a fragment on a type that no value can be at that place adds nothing".fail) {
    same("{ featured { ... on Painting { id ... on Exhibit { ... on Sculpture { title } } } } }")
  }

  test("a selection set where a directive removes each field is an empty object".fail) {
    same("""{ room(id: "r1") { name @include(if: false) } }""")
  }

  test("a field that is selected in a fragment on one type, and with no fragment, is there for each type".fail) {
    same("""{ exhibit(id: "p1") { id ... on Sculpture { id } } }""")
  }
}
