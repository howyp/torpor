package net.andimiller.torpor.conformance

import java.io.File
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.quoted.*
import scala.tasty.inspector.*

/** Sangria is an implementation detail. This suite reads the compiled public API of each library module and fails if a
  * signature has a type of Sangria: the type of a `val`, a parameter or a result of a `def`, or a parent of a class.
  *
  * A member is public here when it and each of its owners have no `private`, no `protected` and no `private[…]`.
  */
final class PublicApiSuite extends munit.FunSuite {

  /** One class of each library module. The directory of its class file has the TASTy files of the module. */
  private val modules: List[Class[?]] = List(
    classOf[net.andimiller.torpor.core.Plan],
    classOf[net.andimiller.torpor.schema.Schema],
    classOf[net.andimiller.torpor.macros.SchemaMacro.type],
    classOf[net.andimiller.torpor.source.Torpor[?]],
    classOf[net.andimiller.torpor.snapshot.SnapshotStore[?]],
    classOf[net.andimiller.torpor.explain.Explain.type],
    classOf[net.andimiller.torpor.relay.Connection[?]],
    classOf[net.andimiller.torpor.http.TorporHttp.type],
    classOf[net.andimiller.torpor.testkit.GoldenGraphqlsTest],
    classOf[net.andimiller.torpor.client.GraphQLClient[?]]
  )

  private def tastyFiles(module: Class[?]): List[String] = {
    val root = Paths.get(module.getProtectionDomain.getCodeSource.getLocation.toURI)
    assert(Files.isDirectory(root), s"$root is not a directory of classes")
    val walk = Files.walk(root)
    try walk.iterator.asScala.map(_.toString).filter(_.endsWith(".tasty")).toList
    finally walk.close()
  }

  private final class SangriaFinder extends Inspector {
    val found   = List.newBuilder[String]
    var members = 0

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit = {
      import quotes.reflect.*

      def isPublic(symbol: Symbol): Boolean =
        symbol.isNoSymbol || symbol.isPackageDef || (
          !symbol.flags.is(Flags.Private) && !symbol.flags.is(Flags.PrivateLocal) && !symbol.flags.is(
            Flags.Protected
          ) &&
            symbol.privateWithin.isEmpty && isPublic(symbol.maybeOwner)
        )

      def check(symbol: Symbol, types: List[TypeRepr]): Unit = {
        members += 1
        types.map(_.show(using Printer.TypeReprCode)).filter(_.contains("sangria.")).foreach { tpe =>
          found += s"${symbol.fullName}: $tpe"
        }
      }

      // Only the signatures are read: the traverser does not go into the body of a `def` or a `val`.
      object signatures extends TreeTraverser {
        override def traverseTree(tree: Tree)(owner: Symbol): Unit = tree match {
          case definition: ClassDef =>
            if (isPublic(definition.symbol)) {
              check(definition.symbol, definition.parents.collect { case parent: TypeTree => parent.tpe })
              traverseTree(definition.constructor)(definition.symbol)
              definition.body.foreach(traverseTree(_)(definition.symbol))
            }
          case definition: DefDef   =>
            if (isPublic(definition.symbol)) {
              val parameters = definition.paramss.flatMap(_.params).collect { case value: ValDef => value.tpt.tpe }
              check(definition.symbol, definition.returnTpt.tpe :: parameters)
            }
          case definition: ValDef   =>
            if (isPublic(definition.symbol)) check(definition.symbol, List(definition.tpt.tpe))
          case _: TypeDef           => ()
          case other                => super.traverseTree(other)(owner)
        }
      }

      tastys.foreach(tasty => signatures.traverseTree(tasty.ast)(Symbol.spliceOwner))
    }
  }

  test("no public signature has a Sangria type") {
    val classpath = sys.props("java.class.path").split(File.pathSeparator).toList
    val finder    = new SangriaFinder
    val files     = modules.flatMap(tastyFiles).distinct
    assert(TastyInspector.inspectAllTastyFiles(files, Nil, classpath)(finder), "the TASTy files could not be read")
    // a guard for the test itself: it read the API, and it can see a type of Sangria where one is
    assert(finder.members > 300, s"only ${finder.members} members were read")
    assertEquals(finder.found.result().sorted, Nil)
  }

  test("the check finds a Sangria type where one is public") {
    val classpath = sys.props("java.class.path").split(File.pathSeparator).toList
    val finder    = new SangriaFinder
    val own       = tastyFiles(classOf[Leak]).filter(_.endsWith("Leak.tasty"))
    assert(TastyInspector.inspectAllTastyFiles(own, Nil, classpath)(finder))
    assertEquals(
      finder.found.result().map(_.takeWhile(_ != ':')).sorted,
      List("net.andimiller.torpor.conformance.Leak.field", "net.andimiller.torpor.conformance.Leak.result")
    )
  }
}

/** What the suite must find, and what it must not. */
final class Leak {
  val field: Option[sangria.ast.Document]                               = None
  def result(name: String): List[sangria.ast.Value]                     = Nil
  private def hidden: Option[sangria.ast.Document]                      = None
  private[conformance] def scoped(document: sangria.ast.Document): Unit = ()
  def inBody: Int = { val local: Option[sangria.ast.Document] = None; local.size }
}
