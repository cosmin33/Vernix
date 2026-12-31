# Vernix Parser Documentation

## Overview

The Vernix parser provides functionality to parse and execute a Scala-like mini programming language. It uses the [fastparse](https://github.com/com-lihaoyi/fastparse) library to parse source code text into executable `Program` objects that can be compiled and executed.

## Key Components

### Main Parser Object: `io.vernix.Parsing`

The parser is implemented in `Parsing.scala` and provides:
- **`parseUnknown(s: String)`**: Parses source code and returns `Either[String, Program[?]]`

A parsed `Program` can then be evaluated (`program.evaluate()`), executed in an effect type (`program.execute[F]()`), or rendered back to text (see [Rendered Output Format](#rendered-output-format)).

## Supported Language Features

### Data Types

The parser supports the following data types:

- **Int**: Integer literals (e.g., `42`, `-10`, `+5`)
- **Double**: Floating-point literals (e.g., `3.14`, `2.0d`, `.5d`)
- **Boolean**: `true` and `false`
- **String**: Double-quoted literals (e.g., `"hello"`)
- **Variables**: Named references to stored values
- **Functions**: Single-parameter functions with type-safe definitions and calls

### Literals

```scala
// Integer literals
42
-10
+123

// Double literals
3.14
2.0d
.5d
-1.23

// Boolean literals
true
false

// String literals
"hello"
```

### Variables

#### Variable Declaration

Use `var` keyword to declare and initialize a variable:

```scala
var x = 10
var name = 2 + 3
```

#### Variable Assignment

Assign new values to existing variables:

```scala
x = x + 5
x = 20
```

#### Variable References

Variables can be used in expressions:

```scala
var y = x * 2
```

### Operators

#### Arithmetic Operators

The parser supports standard arithmetic operations with proper precedence:

- **Multiplication, Division, Modulo**: `*`, `/`, `%` (highest precedence)
- **Addition, Subtraction**: `+`, `-`

```scala
var result = 2 + 3 * 4      // Result: 14 (multiplication first)
var quotient = 10 / 3       // Result: 3 (integer division)
var remainder = 10 % 3      // Result: 1
```

#### Comparison Operators

- **Less than**: `<`
- **Less than or equal**: `<=`
- **Greater than**: `>`
- **Greater than or equal**: `>=`
- **Equal**: `==`
- **Not equal**: `!=`

```scala
var check = x > 10
var isEqual = y == 5
```

#### Logical Operators

- **AND**: `&`
- **OR**: `|`

```scala
var condition = x > 5 & y < 10
var altCondition = x == 0 | y == 0
```

### Control Flow

#### If-Then-Else

Conditional execution with optional `then` keyword:

```scala
if condition then
  statement
else
  statement
```

Example:
```scala
if y > 10 then
  x = x + 10
else
  x = x - 10
```

#### While-Do Loop

Execute a statement repeatedly while a condition is true:

```scala
while condition do
  statement
```

Example:
```scala
while x < 20 do
  x = x + 2
```

#### Repeat-Until Loop

Execute a statement at least once, then repeat until a condition becomes true:

```scala
repeat
  statement
until condition
```

Example:
```scala
repeat
  x = x + 3
until x >= 30
```

### Blocks

Multiple statements can be grouped in blocks using curly braces:

```scala
{
  var x = 5
  x = x + 1
  x
}
```

Statements within blocks are separated by semicolons or newlines.

### Functions

#### Function Definition

Functions are defined using the `def` keyword with a single parameter:

```scala
def functionName(paramName: ParamType) = expression
```

**Example:**
```scala
def double(x: Int) = x * 2
def square(n: Int) = n * n
def increment(value: Int) = value + 1
```

**Supported parameter types:**
- `Int`: Integer parameters
- `Double`: Floating-point parameters
- `Boolean`: Boolean parameters

**Function body:**
- The function body is a single expression
- The return type is inferred from the body expression
- Functions have access to variables defined in the outer scope
- Function parameters are scoped to the function body

#### Function Calling

Functions are called using parentheses with a single argument:

```scala
functionName(argument)
```

**Example:**
```scala
def triple(x: Int) = x * 3
var result = triple(5)  // result = 15
```

Several arguments are passed as one tuple, so `f(a, b)` is the same as `f((a, b))`. An `Int` argument is accepted
where a `Double` is expected. The opening parenthesis must be on the same line as the name.

#### Predefined Names

A program can use variables and functions that come from outside of it. Give the parser their types, and an
interpreter that knows them:

```scala
val names = Map("price" -> "Double", "average" -> "(Double, Int) => Double")
Parsing.parseUnknown("average(price, 3) * 2", names)
```

`Parsing.parseProg` does the same and also returns the type of the program.

#### Complete Function Example

```scala
// Define a function
def addTen(x: Int) = x + 10

// Use the function
var a = 5
var b = addTen(a)     // b = 15
var c = addTen(20)    // c = 30

// Functions can call other expressions
def complex(n: Int) = n * 2 + 3
complex(4)            // Returns 11
```

#### Function Scoping

Functions create a new scope for their parameters:

```scala
var a = 10
def addToA(x: Int) = a + x
a = 20
addToA(5)  // Returns 25 (uses current value of a)
```

The function parameter shadows any variable with the same name:

```scala
var x = 100
def useParam(x: Int) = x * 2
useParam(5)  // Returns 10 (uses parameter x, not outer x)
```

## Parser API

### parseUnknown

Parses a string and returns the parsed program or an error:

```scala
def parseUnknown(s: String): Either[String, Program[?]]
```

**Returns:**
- `Right(program)`: Successfully parsed program
- `Left(errorMessage)`: Parse error with detailed message

**Example:**
```scala
val result = Parsing.parseUnknown("var x = 2 + 3")
result match {
  case Right(program) => println("Parse successful!")
  case Left(error) => println(s"Parse error: $error")
}
```

## Rendered Output Format

Any `Program` (parsed or built with the DSL) can be rendered back to source-like text by interpreting it with `IdentState`, the pretty-printing interpreter in `IdentState.scala`:

```scala
val text: String = program.apply[IdentState].runA(0).value
```

The `0` is the starting indentation. The output follows these rules:

**Literals and expressions**
- Literals render with `toString`: `42`, `3.5`, `true`. String literals render without quotes.
- Every binary operator is fully parenthesized, regardless of precedence: `(2 + (3 * 4))`, `(x < 10)`, `(a && b)`, `(s ++ t)`.
- Unary operators: `(-x)`, `(!b)`, `abs(x)`, `s.len`, `x.toDouble`.
- Tuples render flat: `(1, 2, hello)`. Element access renders as `t._1`.

**Statements**
- Declarations show the inferred type: `var x: Int = (2 + 3)`.
- Assignments: `x = (x + 1)`. Variable references: `x`.
- Functions show parameter and return types, and the body is always a block: `def f(x: Int): Int = { ... }`. Calls: `f(5)`.
- Sequenced statements go one per line. A block `{ ... }` puts its statements on their own lines, indented by two spaces per nesting level.

**Control flow**

Bodies are always rendered as `{ ... }` blocks. A body that is itself a block from the source keeps its own braces rather than getting a second pair. The condition has two shapes:

- A single-line condition is parenthesized inline, and the `do`/`then` keyword is omitted:
  ```
  while (x < 10) {
    x = (x + 1)
  }
  if (i > 0) {
    i
  } else {
    (-i)
  }
  repeat {
    x = (x + 3)
  } until (x >= 30)
  ```
- A multi-line condition (a block with several statements) is rendered as a `{ ... }` block, and the keyword separates it from the body, matching the parser grammar:
  ```
  while {
    var j: Int = 10
    (i < j)
  } do {
    i = (i + 1)
  }
  if {
    var j: Int = 10
    (i < j)
  } then {
    1
  } else {
    2
  }
  repeat {
    i = (i + 1)
  } until {
    var j: Int = 3
    (i >= j)
  }
  ```

**Example**

Source:
```scala
var i = 0
def triple(x: Int) = x * 3
while i < 10 do { i = triple(i) + 1 }
i
```

Rendered:
```
var i: Int = 0
def triple(x: Int): Int = {
  (x * 3)
}
while (i < 10) {
  i = (triple(i) + 1)
}
i
```

The rendered text is for display: it is not guaranteed to parse back, since the parser does not accept the type annotation on `var`, and the inline `while (cond) {` form has no `do`.

## Example Programs

### Example 1: Basic Variables and Arithmetic

**Source Code:**
```scala
var x = 2 + 3 * 4
var y = x - 5 / 2
```

**Explanation:**
- Declares variable `x` and initializes it to `2 + 3 * 4` (equals 14)
- Declares variable `y` and initializes it to `x - 5 / 2` (equals 12, since 5/2 = 2 in integer division)

**Output:**
```
Right(var x: Int = (2 + (3 * 4))
var y: Int = (x - (5 / 2)))
```

### Example 2: Complete Program with Control Flow

**Source Code:**
```scala
var x = 2 + 3 * 4
var y = x - 5 / 2
x = x - 10
if y > 10 then
  x = x + 10
else
  x = x - 10
while x < 20 do
  x = x + 2
repeat
  x = x + 3
until x >= 30
x
```

**Execution trace:**
1. `x = 14` (from `2 + 3 * 4`)
2. `y = 12` (from `14 - 5 / 2` = `14 - 2`)
3. `x = 4` (from `14 - 10`)
4. Since `y > 10` is true, `x = 14` (from `4 + 10`)
5. While loop: `x` increments by 2 until reaching 20: `14 → 16 → 18 → 20`
6. Repeat-until: `x` increments by 3 until `>= 30`: `20 → 23 → 26 → 29 → 32`
7. Returns `32`

**Output:**
```
Right(Success(32))
```

### Example 3: Functions

**Source Code:**
```scala
def triple(x: Int) = x * 3
var a = 5
var b = triple(a)
triple(10)
```

**Explanation:**
- Defines a function `triple` that multiplies its argument by 3
- Declares variable `a` with value 5
- Declares variable `b` and initializes it to `triple(a)` (equals 15)
- Calls `triple(10)` and returns the result (equals 30)

**Output:**
```
Right(Success(30))
```

### Example 4: Functions with Control Flow

**Source Code:**
```scala
var x = 2 + 3 * 4
var y = x - 5 / 2
x = x - 10
if y > 10 then
  x = x + 10
else
  x = x - 10
while x < 20 do
  x = x + 2
repeat
  x = x + 3
until x >= 30
def triple(x: Int) = x * 3
x = x + triple(5)
x
```

**Execution trace:**
1. `x = 14` (from `2 + 3 * 4`)
2. `y = 12` (from `14 - 5 / 2` = `14 - 2`)
3. `x = 4` (from `14 - 10`)
4. Since `y > 10` is true, `x = 14` (from `4 + 10`)
5. While loop: `x` increments by 2 until reaching 20: `14 → 16 → 18 → 20`
6. Repeat-until: `x` increments by 3 until `>= 30`: `20 → 23 → 26 → 29 → 32`
7. Defines function `triple`
8. `x = 47` (from `32 + triple(5)` = `32 + 15`)
9. Returns `47`

**Output:**
```
Right(Success(47))
```

## Operator Precedence

From highest to lowest precedence:

1. **Literals and Variables**: `42`, `x`, `true`
2. **Parentheses**: `( ... )`
3. **Unary**: `-x`, `!x`, and the postfix `._1`, `.toDouble`, `.len`
4. **Multiplicative**: `*`, `/`, `%`
5. **Additive**: `+`, `-`
6. **Comparison**: `<`, `<=`, `>`, `>=`, `==`, `!=`
7. **Logical**: `&` or `&&`, `|` or `||`
8. **Assignment**: `=`
9. **Control Flow**: `if-then-else`, `while-do`, `repeat-until`

## Type System

The parser includes automatic type inference and checking:

### Supported Types

- **Int**: Integer numbers
- **Double**: Floating-point numbers
- **Boolean**: True/false values
- **String**: Text strings (via type system, limited parser support)
- **Unit**: Represents no value (from statements)

### Type Coercion

The parser handles type coercion for numeric operations:
- `Int` + `Double` → `Double`
- `Double` + `Int` → `Double`
- `Int` operations → `Int`
- `Double` operations → `Double`

### Type Checking

The parser enforces type constraints:
- Conditions in `if`, `while`, `repeat-until` must be `Boolean`
- Arithmetic operations require numeric types (`Int` or `Double`)
- Boolean operators (`&`, `|`) require `Boolean` operands
- Variables maintain their declared type

## Error Handling

The parser provides detailed error messages for:
- Syntax errors (unexpected tokens, missing keywords)
- Type errors (incompatible types in operations)
- Undefined variables
- Invalid operator usage

**Example error:**
```scala
Parsing.parseUnknown("var x = 5 + true")  // Type error: cannot add Int and Boolean
```

## Running the Parser

### Tests

Parser behaviour is exercised by the test suite:

```bash
sbt "testOnly io.vernix.ParsingSpec"
```

### Programmatically

```scala
import io.vernix.{Parsing, VarHeap}
import cats.Eval
import cats.data.EitherT

// Execution must use a lazy effect. `Try` is eager and therefore unsuitable:
// the interpreter relies on `Defer` to delay evaluation, but `Try` evaluates
// eagerly when constructed. `Lazy` defers via `Eval` and is
// `Eval[Either[Throwable, A]]` underneath.
type Lazy[A] = EitherT[Eval, Throwable, A]

// Parse a program
val source = """
  var x = 10
  x = x * 2
  x
"""

Parsing.parseUnknown(source) match {
  case Right(program) =>
    // Execute the program; `.value.value` runs the Eval and yields
    // Either[Throwable, A]
    val result = program.execute[Lazy](VarHeap.empty).value.value
    println(s"Result: $result")
  case Left(error) =>
    println(s"Parse error: $error")
}
```

## Implementation Details

### Parser Architecture

The parser is built using `fastparse` with the following components:

- **Lexical elements**: Character predicates for identifiers, operators, whitespace
- **Expression parsers**: Recursive descent parser for expressions with precedence
- **Statement parsers**: Parsers for control flow and variable statements
- **Type-aware parsing**: Integration with the Vernix type system via `Prog.Aux[T]`

### Key Parser Functions

- `factor`: Parses atomic expressions (literals, variables, parenthesized expressions)
- `divMul`: Handles `*`, `/`, `%` with left associativity
- `additionSubtraction`: Handles `+`, `-` with left associativity
- `comparison`: Handles comparison operators
- `andOr`: Handles logical operators
- `statement`: Dispatches to control flow or expression parsers
- `block`: Parses statement blocks
- `prog`: Top-level program parser

### Helper Classes

**`Prog` trait**: A type-erased wrapper that preserves runtime type information:
```scala
trait Prog {
  type T
  def `type`: Type[T]
  def program: Program[T]
}
```

This allows the parser to work with heterogeneous program types while maintaining type safety.

## Limitations

Current parser limitations:

1. **String operations**: String literals parse, but there are no string operators in the parser syntax
2. **Multi-parameter functions**: Only single-parameter functions are supported
3. **Comments**: No support for code comments
4. **Arrays/Collections**: Not supported in the parser
5. **Import statements**: No module/import system

## Future Extensions

Potential enhancements for the parser:

- String operations in the parser syntax
- Multi-parameter functions
- Lambda expressions
- Higher-order functions
- Pattern matching
- Collection literals and operations
- Comment support
- Error recovery for better error messages
- Source location tracking for debugging

## Testing

For comprehensive examples of using the parser and the Vernix DSL, see the test suite in `src/test/scala/io/vernix/`. The test suite includes:

- **ParsingSpec.scala**: Parser syntax, type errors, rendering, and end-to-end example programs
- **IdentStateSpec.scala**: Rendered output format and indentation
- **ControlFlowSpec.scala**: Examples of if-then-else, while-do, and repeat-until constructs
- **VariableSpec.scala**: Variable declaration, assignment, and scoping examples
- **ProgramSpec.scala**: DSL usage examples for all operations
- **TypeSpec.scala**: Type system behavior and type inference examples

Run the tests with:
```bash
sbt test
```

See the [README](README.md#testing) for more details on the test suite.
