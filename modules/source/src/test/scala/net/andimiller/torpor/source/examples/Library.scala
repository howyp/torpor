package net.andimiller.torpor.source.examples

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import net.andimiller.torpor.core.{FieldCoordinate, FieldError, HookError, InvalidInputException, ObjectType}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

/** An interface with two implementers, where one helper resolves a field on both. A root field returns one of several
  * classes, and a union is a Scala union type. No value has a codec, and no value has a `__typename`.
  */
object Library {

  /** The branches that a query reads from: the key of each field of a collection. */
  final case class Held(branches: List[String]) {
    def required: NonEmptyList[String] =
      NonEmptyList.fromList(branches).getOrElse(throw new InvalidInputException("no branch was given"))
  }

  final case class Branch(id: String, name: String) {
    def held: Held = Held(List(id))
  }

  final case class BranchSet(branches: List[Branch]) {
    def held: Held = Held(branches.map(_.id).distinct)
  }

  final case class Book(id: String, title: String)

  // Branch, BranchSet and Book are values of interfaces, and OnLoan and Missing of a union whose members have other
  // names. Each ObjectType says which member a class is.
  final case class OnLoan(book: String, held: Held)
  final case class Missing(missing: List[String])

  val objects = (
    ObjectType["Branch", Branch],
    ObjectType["BranchSet", BranchSet],
    ObjectType["Book", Book],
    ObjectType["Loan", OnLoan],
    ObjectType["NotHeld", Missing]
  )

  /** A Scala union type. It needs no encoder. */
  type LoanResult = OnLoan | Missing

  final class BranchNotFound(val id: String) extends RuntimeException(s"branch $id not found")

  val BranchNotFoundCode = "BRANCH_NOT_FOUND"

  final class Backend {
    private val branches = List(Branch("b1", "Central"), Branch("b2", "North"), Branch("b3", "Quay"))
    private val genres   = Map("b1" -> List("travel", "crime"), "b2" -> List("crime", "poetry"), "b3" -> Nil)
    private val books    = List(
      (Book("k1", "Dune"), Set("b1", "b2"), 7),
      (Book("k2", "Emma"), Set("b3"), 14),
      (Book("k3", "Ulysses"), Set("b1"), 21)
    )

    def branch(id: String): IO[Branch] = IO.fromOption(branches.find(_.id == id))(new BranchNotFound(id))

    def genresOf(id: String): IO[List[String]] = IO.pure(genres.getOrElse(id, Nil))

    def booksIn(held: NonEmptyList[String]): IO[List[Book]] =
      IO.pure(books.collect { case (book, in, _) if held.exists(in) => book })

    def book(id: String): IO[Option[Book]]                  = IO.pure(books.collectFirst { case (book, _, _) if book.id == id => book })

    /** The days of a loan grow with the number of branches. */
    def days(held: NonEmptyList[String], book: String): IO[Int] =
      IO.pure(books.collectFirst { case (found, _, days) if found.id == book => days * held.size }.getOrElse(0))
  }

  /** Answers each key on its own. */
  def each[K, V](keys: NonEmptyList[K])(run: K => IO[V]): IO[Map[K, V]] =
    keys.toList.distinct.parTraverse(key => run(key).tupleLeft(key)).map(_.toMap)

  /** A field of a collection, resolved the same way on each type of collection. `A` is the type of the field's
    * arguments, which comes from the SDL. This is `inline` because the reader of `A` is made where `A` is known.
    */
  inline def collected[T <: String, N <: String, A, R <: String, P, V](
      coordinate: FieldCoordinate.Of[T, N, A, R],
      heldOf: P => Held
  )(run: (A, Held) => IO[V]) =
    resolver.field[IO](coordinate).key(heldOf).batch((args, helds) => each(helds)(run(args, _)))

  val ofBranch: Branch => Held = _.held
  val ofSet: BranchSet => Held = _.held

  object Branches {

    val sdl = schema.definition("""
      interface Node {
        id: ID!
      }

      # What a query reads from: one branch, or several read as one
      interface Collection {
        branches: [Branch!]!
        genres: [String!]!
        book(id: ID!): Book
        loan(book: ID!): LoanResult!
      }

      type Branch implements Node & Collection {
        id: ID!
        name: String!
      }

      type BranchSet implements Collection {
        branches: [Branch!]!
      }

      type Book implements Node {
        id: ID!
        title: String!
      }

      extend type Query {
        node(id: ID!): Node
        branch(id: ID!): Branch
        branchSet(ids: [ID!]!): BranchSet!
        # one branch as itself, several as a set
        collection(ids: [ID!]!): Collection!
      }

      extend type Branch {
        branches: [Branch!]!
        genres: [String!]!
        book(id: ID!): Book
      }

      extend type BranchSet {
        genres: [String!]!
        book(id: ID!): Book
      }
      """)

    // A field bound to a val gives its arguments a name. `Branch` and `BranchSet` declare the same arguments for
    // this field, so one function serves both types.
    private val bookField = sdl.Branch.book

    def apply(backend: Backend) = {
      def set(ids: List[String]): IO[BranchSet] = ids.distinct.parTraverse(backend.branch).map(BranchSet(_))

      /** Any entity by its id. The result is the value itself, not its JSON. */
      def node(id: String): IO[Option[Branch | Book]]           =
        backend.branch(id).map(Option(_)).recoverWith { case _: BranchNotFound => backend.book(id) }

      def collection(ids: List[String]): IO[Branch | BranchSet] =
        set(ids).map(found =>
          found.branches match {
            case List(only) => only
            case _          => found
          }
        )

      def genres(held: Held): IO[List[String]] =
        held.required.toList.parTraverse(backend.genresOf).map(_.flatten.distinct.sorted)

      def book(args: bookField.Args, held: Held): IO[Option[Book]] =
        backend.booksIn(held.required).map(_.find(_.id == args.id))

      Source[IO]("branches", sdl)(
        (
          resolver.root[IO](sdl.Query.node)(args => node(args.id)),
          resolver.root[IO](sdl.Query.branch)(args => backend.branch(args.id).map(Option(_))),
          resolver.root[IO](sdl.Query.branchSet)(args => set(args.ids)),
          resolver.root[IO](sdl.Query.collection)(args => collection(args.ids))
        ),
        (
          resolver
            .field[IO](sdl.Branch.branches)
            .key((branch: Branch) => branch)
            .batch((_, keys) => keys.toList.distinct.map(branch => branch -> List(branch)).toMap.pure[IO]),
          collected(sdl.Branch.genres, ofBranch)((_, held) => genres(held)),
          collected(sdl.BranchSet.genres, ofSet)((_, held) => genres(held)),
          collected(sdl.Branch.book, ofBranch)(book),
          collected(sdl.BranchSet.book, ofSet)(book)
        )
      )
    }
  }

  object Loans {

    val sdl = schema.definition("""
      type Loan {
        book: ID!
      }

      type NotHeld {
        missing: [ID!]!
      }

      union LoanResult = Loan | NotHeld

      extend type Branch { loan(book: ID!): LoanResult! }
      extend type BranchSet { loan(book: ID!): LoanResult! }
      extend type Loan { days: Int! }
      """)

    private val loanField = sdl.Branch.loan

    def apply(backend: Backend) = {
      def loan(args: loanField.Args, held: Held): IO[LoanResult] =
        backend.booksIn(held.required).map { available =>
          if (available.exists(_.id == args.book)) OnLoan(args.book, held) else Missing(List(args.book))
        }

      Source[IO]("loans", sdl)(
        collected(sdl.Branch.loan, ofBranch)(loan),
        collected(sdl.BranchSet.loan, ofSet)(loan),
        resolver
          .field[IO](sdl.Loan.days)
          .key((loan: OnLoan) => loan)
          .batch((_, keys) => each(keys)(loan => backend.days(loan.held.required, loan.book)))
      )
    }
  }

  /** How a failure reads to a client. */
  def errors(coordinate: FieldCoordinate, throwable: Throwable): IO[HookError] = IO.pure(
    throwable match {
      case e: InvalidInputException =>
        HookError(Option(e.getMessage).getOrElse("invalid input"), FieldError.InvalidInput)
      case e: BranchNotFound        => HookError(s"Branch ${e.id} was not found.", BranchNotFoundCode)
      case _                        => HookError("internal error", FieldError.UpstreamUnavailable)
    }
  )

  // `OnLoan` and `Missing` are returned only as a `LoanResult`, and their ObjectType values say which member each is
  def torpor(backend: Backend): Torpor[IO] =
    Torpor[IO]((Branches(backend), Loans(backend)), objects)
      .withErrors(errors)
}
