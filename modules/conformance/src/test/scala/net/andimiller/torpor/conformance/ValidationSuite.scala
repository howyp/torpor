package net.andimiller.torpor.conformance

import cats.data.NonEmptyChain
import net.andimiller.torpor.schema.*
import SpecRule.*

/** The part of the specification that a case is about. */
enum SpecRule(val label: String) {
  case DocumentSyntax extends SpecRule("document syntax")
  case ExecutableDefinitions extends SpecRule("5.1.1 Executable Definitions")
  case OperationNameUniqueness extends SpecRule("5.2.1.1 Operation Name Uniqueness")
  case LoneAnonymousOperation extends SpecRule("5.2.2.1 Lone Anonymous Operation")
  case OperationSelection extends SpecRule("operation selection")
  case OperationType extends SpecRule("operation type")
  case FragmentNameUniqueness extends SpecRule("5.5.1.1 Fragment Name Uniqueness")
  case FragmentTypeExistence extends SpecRule("5.5.1.2 Fragment Spread Type Existence")
  case FragmentCycles extends SpecRule("5.5.2.1 Fragment Spreads Must Not Form Cycles")
  case FieldSelections extends SpecRule("5.3.1 Field Selections")
  case FieldSelectionMerging extends SpecRule("5.3.2 Field Selection Merging")
  case LeafFieldSelections extends SpecRule("5.3.3 Leaf Field Selections")
  case ArgumentNames extends SpecRule("5.4.1 Argument Names")
  case ArgumentUniqueness extends SpecRule("5.4.2 Argument Uniqueness")
  case RequiredArguments extends SpecRule("5.4.2.1 Required Arguments")
  case DirectiveNames extends SpecRule("5.7.1 Directives Are Defined")
  case DirectiveLocations extends SpecRule("5.7.2 Directives Are In Valid Locations")
  case UniqueDirectivesPerLocation extends SpecRule("5.7.3 Directives Are Unique Per Location")
  case VariableUniqueness extends SpecRule("5.8.1 Variable Uniqueness")
  case VariablesAreInputTypes extends SpecRule("5.8.2 Variables Are Input Types")
  case UndefinedVariables extends SpecRule("5.8.3 All Variable Uses Defined")
  case VariableUsages extends SpecRule("5.8.5 All Variable Usages Are Allowed")
  case Unsupported extends SpecRule("unsupported")
}

/** Validation conformance: Sangria applies the rules, and this suite tests them through Torpor.
  *
  * The fixture queries follow the examples of section 5 of the GraphQL specification, cross-checked against grackle's
  * conformance suites (`modules/core/src/test/scala/conformance/Validation*Suite.scala`, Apache 2.0). Each case names
  * the rule it targets, so a rule that silently stops firing shows up as a failure rather than a passing document.
  */
class ValidationSuite extends munit.FunSuite {

  /** The schema of the specification's section 5 examples, minus the parts the M0 subset does not use. */
  private val specSdl = SdlFragment(
    "spec",
    """
      |type Query {
      |  dog: Dog
      |  pet: Pet
      |  catOrDog: CatOrDog
      |  human: Human
      |  search(term: String!): [Pet!]!
      |  withDefault(x: Int! = 1): Int
      |  version: String
      |}
      |
      |type Mutation {
      |  addPet(input: PetInput!): Pet
      |}
      |
      |enum DogCommand { SIT DOWN HEEL }
      |
      |interface Pet { name: String! }
      |
      |type Dog implements Pet {
      |  name: String!
      |  nickname: String
      |  barkVolume: Int
      |  doesKnowCommand(dogCommand: DogCommand!): Boolean!
      |  owner: Human
      |}
      |
      |type Cat implements Pet {
      |  name: String!
      |  nickname: String
      |  meowVolume: Int
      |}
      |
      |type Human { name: String! pets: [Pet!] }
      |
      |union CatOrDog = Cat | Dog
      |
      |input PetInput { name: String! nickname: String barkVolume: Int }
      |""".stripMargin
  )

  private val petShop = List(
    SdlFragment(
      "pets",
      """
        |enum Species { DOG CAT RABBIT }
        |type Pet { id: ID! name: String! species: Species! }
        |extend type Query { pets(species: Species, first: Int = 20): [Pet!]! }
        |""".stripMargin
    ),
    SdlFragment(
      "owners",
      """
        |type Owner { id: ID! name: String! email: String! }
        |extend type Pet { owner: Owner! }
        |""".stripMargin
    )
  )

  private def schemaOf(fragments: List[SdlFragment]): Schema =
    Schema.merge(fragments) match {
      case Right(schema) => schema
      case Left(errs)    => fail(errs.toChain.toList.map(_.render).mkString("; "))
    }

  private lazy val spec  = schemaOf(List(specSdl))
  private lazy val shop  = schemaOf(petShop)
  private lazy val plain = schemaOf(List(SdlFragment("plain", "type Query { a: Int }")))

  private def errorList(errors: NonEmptyChain[ValidationError]): String =
    errors.toChain.toList.map(_.render).mkString("\n")

  private def valid(name: String, query: String, schema: Schema = spec): Unit =
    test(s"valid: $name") {
      Executable.parse(schema, query) match {
        case Right(_)     => ()
        case Left(errors) => fail(errorList(errors))
      }
    }

  /** `rule` is the part of the specification. `violation` is the name of the check that must refuse the query. */
  private def invalid(
      name: String,
      query: String,
      rule: SpecRule,
      violation: String,
      schema: Schema = spec
  ): Unit =
    test(s"invalid: $name") {
      Executable.parse(schema, query) match {
        case Right(_)     =>
          fail(s"expected ${rule.label}, but the query was accepted")
        case Left(errors) =>
          val matched = errors.toChain.exists(_.rule == violation)
          assert(matched, s"expected $violation for ${rule.label}, got:\n${errorList(errors)}")
      }
    }

  // 5.1.1 Executable Definitions

  invalid(
    "a type system definition in a query document",
    "type Foo { a: Int }",
    ExecutableDefinitions,
    "NonExecutableDefinition"
  )

  // 5.2.1.1 Operation Name Uniqueness

  invalid(
    "two operations with the same name",
    "query A { version } query A { version }",
    OperationNameUniqueness,
    "DuplicateOperationName"
  )

  valid("two operations with different names", "query A { version } query B { version }")

  // 5.2.2.1 Lone Anonymous Operation

  invalid(
    "two anonymous operations",
    "{ version } { dog { name } }",
    LoneAnonymousOperation,
    "AnonOperationNotAlone"
  )

  invalid(
    "an anonymous operation next to a named one",
    "{ version } query A { version }",
    LoneAnonymousOperation,
    "AnonOperationNotAlone"
  )

  valid("a lone anonymous operation", "{ version }")

  // 5.3.1 Field Selections

  invalid(
    "a field the type does not define",
    "{ dog { meowVolume } }",
    FieldSelections,
    "UndefinedField"
  )

  invalid(
    "an alias cannot rename an undefined field to a defined one",
    "{ dog { barkVolume: kawVolume } }",
    FieldSelections,
    "UndefinedField"
  )

  valid("an alias may rename a defined field", "{ dog { name: nickname } }")
  valid("an interface field on an interface", "{ pet { name } }")
  valid("__typename on a union", "{ catOrDog { __typename } }")

  invalid(
    "a field selection on a union selects a member field directly",
    "{ catOrDog { name } }",
    FieldSelections,
    "UndefinedField"
  )

  invalid(
    "an introspection field next to a field that a source resolves",
    "{ __schema { types { name } } version }",
    Unsupported,
    "Unsupported"
  )

  valid("a query of introspection fields alone", "{ __schema { types { name } } __typename }")

  // 5.3.2 Field Selection Merging (partial: arguments and response keys, not cross-fragment)

  invalid(
    "the same response key with different arguments",
    """{ search(term: "a") { name } search(term: "b") { name } }""",
    FieldSelectionMerging,
    "SelectionConflict"
  )

  invalid(
    "one alias for two different fields",
    "{ dog { x: name x: nickname } }",
    FieldSelectionMerging,
    "SelectionConflict"
  )

  valid("the same field twice with the same arguments", """{ search(term: "a") { name } search(term: "a") { name } }""")

  // 5.3.3 Leaf Field Selections

  invalid(
    "a selection set on a scalar",
    "{ dog { name { length } } }",
    LeafFieldSelections,
    "NoSubselectionAllowed"
  )

  invalid("an object field without a selection set", "{ dog }", LeafFieldSelections, "RequiredSubselection")

  valid("an object field with a selection set", "{ dog { name } }")

  // 5.4.1 Argument Names

  invalid(
    "an argument the field does not define",
    """{ search(term: "a", nope: 1) { name } }""",
    ArgumentNames,
    "UnknownArg"
  )

  invalid(
    "an argument the directive does not define",
    "{ dog { name @include(if: true, nope: 1) } }",
    ArgumentNames,
    "UnknownDirectiveArg"
  )

  valid("a defined argument", """{ search(term: "a") { name } }""")

  // 5.4.2 Argument Uniqueness

  invalid(
    "the same argument twice",
    """{ search(term: "a", term: "b") { name } }""",
    ArgumentUniqueness,
    "DuplicateArgName"
  )

  // 5.4.2.1 Required Arguments

  invalid("a required argument omitted", "{ search { name } }", RequiredArguments, "MissingFieldArg")
  invalid(
    "a required argument omitted on a nested field",
    "{ dog { doesKnowCommand } }",
    RequiredArguments,
    "MissingFieldArg"
  )
  invalid(
    "a required directive argument omitted",
    "{ dog { name @skip } }",
    RequiredArguments,
    "MissingFieldArg"
  )

  valid("a non-null argument with a default may be omitted", "{ withDefault }")

  // 5.5.1.1 Fragment Name Uniqueness

  invalid(
    "two fragments with the same name",
    "fragment F on Dog { name } fragment F on Dog { nickname } { dog { ...F } }",
    FragmentNameUniqueness,
    "DuplicateFragmentName"
  )

  // 5.5.1.2 Fragment Spread Type Existence

  invalid(
    "a fragment on a type that does not exist",
    "fragment F on Nope { name } { dog { ...F } }",
    FragmentTypeExistence,
    "UnknownType"
  )

  invalid(
    "a fragment on a scalar",
    "fragment F on String { length } { dog { ...F } }",
    FragmentTypeExistence,
    "FragmentOnNonCompositeError"
  )

  invalid(
    "a spread of an undefined fragment",
    "{ dog { ...Nope } }",
    FragmentTypeExistence,
    "UnknownFragment"
  )

  invalid(
    "an inline fragment on a scalar",
    "{ dog { ... on String { length } } }",
    FragmentTypeExistence,
    "InlineFragmentOnNonCompositeError"
  )

  valid("a fragment spread of a defined fragment", "fragment F on Dog { name } { dog { ...F } }")
  valid("an inline fragment on a matching object", "{ pet { ... on Dog { barkVolume } } }")
  valid("an inline fragment without a type condition", "{ dog { ... { name } } }")

  // 5.5.2.1 Fragment Spreads Must Not Form Cycles

  invalid(
    "two fragments spreading each other",
    "fragment A on Dog { ...B } fragment B on Dog { ...A } { dog { ...A } }",
    FragmentCycles,
    "CycleError"
  )

  invalid("a fragment spreading itself", "fragment A on Dog { ...A } { dog { ...A } }", FragmentCycles, "CycleError")

  valid(
    "a diamond-shaped fragment graph",
    "fragment A on Dog { ...B ...C } fragment B on Dog { name } fragment C on Dog { ...B } { dog { ...A } }"
  )

  // 5.7.1 / 5.7.2 / 5.7.3 Directives

  invalid("an undefined directive", "{ dog { name @nope } }", DirectiveNames, "UnknownDirective")

  invalid(
    "a directive on an operation",
    "query @skip(if: true) { dog { name } }",
    DirectiveLocations,
    "MisplacedDirective"
  )

  invalid(
    "the same directive twice on one location",
    "{ dog { name @skip(if: true) @skip(if: false) } }",
    UniqueDirectivesPerLocation,
    "DuplicateDirective"
  )

  invalid(
    "a directive that the schema does not have",
    "{ dog { name @defer } }",
    DirectiveNames,
    "UnknownDirective"
  )

  valid("a directive in a valid location", "{ dog { name @include(if: true) } }")

  // 5.8.1 Variable Uniqueness

  invalid(
    "the same variable defined twice",
    "query Q($a: Int, $a: String) { version }",
    VariableUniqueness,
    "DuplicateVariable"
  )

  // 5.8.2 Variables Are Input Types

  invalid(
    "a variable of an object type",
    "query Q($d: Dog) { dog { name } }",
    VariablesAreInputTypes,
    "NonInputTypeOnVar"
  )

  invalid(
    "a variable of an undefined type",
    "query Q($d: Nope) { dog { name } }",
    VariablesAreInputTypes,
    "UnknownType"
  )

  valid("a variable of an enum type", "query Q($cmd: DogCommand!) { dog { doesKnowCommand(dogCommand: $cmd) } }")
  valid("a variable of an input object type", "mutation Q($p: PetInput!) { addPet(input: $p) { name } }")

  // 5.8.3 All Variable Uses Defined

  invalid(
    "an undefined variable",
    "query Q { dog { doesKnowCommand(dogCommand: $cmd) } }",
    UndefinedVariables,
    "UndefinedVarByOp"
  )

  invalid(
    "an undefined variable used only inside a spread fragment",
    "query Q { dog { ...F } } fragment F on Dog { doesKnowCommand(dogCommand: $cmd) }",
    UndefinedVariables,
    "UndefinedVarByOp"
  )

  valid(
    "a variable defined by the operation and used inside a spread fragment",
    "query Q($cmd: DogCommand!) { dog { ...F } } fragment F on Dog { doesKnowCommand(dogCommand: $cmd) }"
  )

  // 5.8.5 All Variable Usages Are Allowed

  invalid(
    "a variable of a type that its position does not take",
    "query Q($term: Int) { search(term: $term) { name } }",
    VariableUsages,
    "BadVarPosition"
  )

  invalid(
    "a nullable variable in a non-null position",
    "query Q($term: String) { search(term: $term) { name } }",
    VariableUsages,
    "BadVarPosition"
  )

  valid("a nullable variable in a non-null position that has a default", "query Q($x: Int) { withDefault(x: $x) }")

  // operation type and operation selection

  valid("a mutation when the schema has one", "mutation { addPet(input: { name: \"Rex\" }) { name } }")

  invalid(
    "a mutation when the schema has no mutation root",
    "mutation { a }",
    OperationType,
    "OperationType",
    schema = plain
  )

  valid("a query on the plain schema", "{ a }", schema = plain)

  test("an operationName selects among several operations") {
    val document = "query A { version } mutation B { addPet(input: { name: \"Rex\" }) { name } }"
    assertEquals(Executable.validate(spec, document, Some("A")).map(_.operation.kind), Right(OperationKind.Query))
    assertEquals(Executable.validate(spec, document, Some("B")).map(_.operation.kind), Right(OperationKind.Mutation))
  }

  test("an operationName is required when the document has several operations") {
    val result = Executable.validate(spec, "query A { version } query B { version }", None)
    assert(result.left.exists(_.toChain.exists(_.rule == ValidationError.OperationSelection)))
  }

  test("an unknown operationName is an error") {
    val result = Executable.validate(spec, "query A { version }", Some("Nope"))
    assert(
      result.left.exists(
        _.toChain.exists(e => e.rule == ValidationError.OperationSelection && e.render.contains("'Nope'"))
      )
    )
  }

  test("subscriptions are rejected as unimplemented") {
    val result = Executable.validate(spec, "subscription { version }")
    assert(
      result.left.exists(
        _.toChain.exists(e => e.rule == ValidationError.Unsupported && e.render.contains("subscriptions"))
      )
    )
  }

  // the pet shop query from the pitch, as the planner will receive it

  test("the pet shop query validates and keeps aliases intact") {
    val query =
      """query AdoptionReport($first: Int) {
        |  dogs: pets(species: DOG, first: $first) {
        |    name
        |    owner { name email }
        |    ...petFields
        |  }
        |}
        |fragment petFields on Pet { id species }
        |""".stripMargin

    Executable.validate(shop, query, Some("AdoptionReport")) match {
      case Left(errors)     => fail(errorList(errors))
      case Right(validated) =>
        val operation = validated.operation
        assertEquals(operation.kind, OperationKind.Query)
        assertEquals(operation.name, Some("AdoptionReport"))
        operation.selections match {
          case List(field: FieldSelection) =>
            assertEquals(field.responseKey, "dogs")
            assertEquals(field.name, "pets")
            assertEquals(
              field.selections.map {
                case f: FieldSelection => f.responseKey
                case s: FragmentSpread => "..." + s.name
                case _: InlineFragment => "..."
              },
              List("name", "owner", "...petFields")
            )
          case other                       => fail(s"expected one root field, got $other")
        }
    }
  }
}
