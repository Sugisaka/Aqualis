# Aqualis

- [Prerequisites](#prerequisites)
- [Running a Source File](#running-a-source-file)
- [Preamble](#preamble)
- [Settings](#settings)
- [Comments](#comments)
- [Defining and Assigning Variables](#defining-and-assigning-variables)
- [Console Output](#console-output)
- [Arithmetic Operations](#arithmetic-operations)
- [Aqualis Mathematical Functions](#aqualis-mathematical-functions)
- [Arrays](#arrays)
- [Conditional Branches](#conditional-branches)
- [Loops](#loops)
- [Expressions and Functions](#expressions-and-functions)
- [File I/O](#file-io)
- [Linear Algebra](#linear-algebra)
- [OpenMP](#openmp)
- [OpenACC](#openacc)
- [Class Definition Example](#class-definition-example)
- [Symbolic Differentiation](#symbolic-differentiation)
- [Generated Outputs and Diagnostics](#generated-outputs-and-diagnostics)
- [Advanced Numerical Computation](#advanced-numerical-computation)
- [Data Visualization](#data-visualization)
- [Web Content Generation](#web-content-generation)

## Prerequisites

[Back to top](#aqualis)

- Install the .NET 10 SDK. Running F# scripts requires the F# compiler and F# Interactive (`dotnet fsi`) included with the SDK. If you use Visual Studio or Build Tools for Visual Studio, also select **F# desktop language support**.
- Ensure NuGet.org is accessible so the Aqualis package can be restored on first use. The examples below use `#r "nuget: Aqualis, 188.1.6"`.
- To compile or run generated source code, install the compiler or runtime and any libraries required by the selected target language.

## Running a Source File

[Back to top](#aqualis)

Run an F# script file with the `.fsx` extension. Aqualis writes source code or documents to the output directory according to the targets selected in `Compile`. Fortran and C99 also generate a shell script for compiling and running the generated `.f90` or `.c` source file. `Numeric` evaluates directly and does not generate a source file. Create the output directory before running the script.

## Preamble

[Back to top](#aqualis)

Begin each `.fsx` file as follows:

```fsharp
//#############################################################################
// project title
let projectname = "template"
let version = "1.0.0"
//#############################################################################
 
let outputdir = @"C:\home\work"

#r "nuget: Aqualis, 188.1.6"
 
open Aqualis
 
Compile [Fortran] outputdir projectname version <| fun ctx ->
    (program body)
```

- Line 2: Describe the program. A description may span multiple lines, but each line must start with `//`.
- Line 3: Specify the project name inside `""`. ASCII letters, digits, and underscores may be used.
- Line 4: Specify an arbitrary version string for the generated project. This is separate from the Aqualis package version.
- Line 7: Specify the source-file output directory.
- Line 9: Load Aqualis 188.1.6 from NuGet.
- Line 11: Open the `Aqualis` namespace.
- Line 13: Specify target languages inside `[]`. Separate multiple targets with semicolons (`;`). Supported targets are:
  - Fortran
  - C99
  - Python
  - LaTeX
  - HTML
  - HTMLSequenceDiagram
  - JavaScript
  - PHP
  - Numeric (evaluates directly without generating a source file)
- Operations unsupported by a selected target raise an error. `HTML` and `HTMLSequenceDiagram` cannot be selected together because they use the same output file.
- Line 13: `ctx` is the context used for code generation. You may choose another name.

In the following example, `ctx.print.s "aaa"` and `ctx.print.s "bbb"` are converted to Fortran. `ctx.print.s "ccc"` is outside the callback because its indentation has returned, so it is not part of the generated code.

```fsharp
Compile [Fortran] outputdir projectname version <| fun ctx ->
    ctx.print.s "aaa"
    ctx.print.s "bbb"
ctx.print.s "ccc"
```

## Settings

[Back to top](#aqualis)

### Debug mode

The following enables debug mode for subsequent operations. In debug mode, Aqualis generates runtime checks for array-index bounds, array sizes, and related array operations.

```fsharp
ctx.Setting.DebugMode ON
```

Use the following to return to normal mode.

```fsharp
ctx.Setting.DebugMode OFF
```

### Numeric-to-string formatting

The following sets the field width used when converting integer values to strings to eight characters. The default is 12 characters. This setting is used for console output, text-file output, and file names that contain integer values.

```fsharp
ctx.Setting.IntToStringFormat 8
```

The following sets the field width used when converting double-precision floating-point values to strings to 27 characters, with 17 digits after the decimal point. The default is also `(27,17)`. This setting is used for console output and text-file input and output, among other operations.

```fsharp
ctx.Setting.DoubleToStringFormat (27,17)
```

### Compiler options

You can add options to the command that compiles the generated source file. The following adds the optimization option `-O2`. Do not include the leading hyphen in the argument.

```fsharp
ctx.Setting.Option "O2"
```

## Comments

[Back to top](#aqualis)

- Block comment: enclose text in `(*` and `*)`. A block comment may span multiple lines.
- Line comment: text from `//` to the end of the line is a comment.

### Comments in generated source files

Comments written with `ctx.group.comment` are also emitted into generated source files.

```fsharp
ctx.group.comment "This comment is also written to the generated code"
```

### Documentation comments

F# documentation comments may be used. They are not copied to the generated source code.

### Disabling a group of commands

Use `ctx.group.whenEnabled` to enable or disable part of code generation conditionally. The body in the following example is not generated.

```fsharp
ctx.group.whenEnabled false <| fun () ->
    ctx.print.s "This line is not generated"
```

The rest of this manual assumes that the Aqualis context passed to `Compile` is named `ctx`.

## Defining and Assigning Variables

[Back to top](#aqualis)

Declare a variable as follows:

```fsharp
ctx.ch.i <| fun x ->
```

The `i` identifies the variable type, and `x` is the F# name used in the callback. Indent subsequent lines; `x` remains available until the indentation returns.

Use `ctx.ch.I`, `ctx.ch.D`, or `ctx.ch.Z` to request a name in the generated source. In this example, Aqualis attempts to generate a variable named `aaa`. If that name is unavailable, for example because it is already in use, Aqualis assigns another name automatically.

```fsharp
ctx.ch.I "aaa" <| fun x ->
```

|Specifier|Aqualis type|Variable type|
|---|---|---|
|`i`|`int0`|Integer|
|`d`|`double0`|Double-precision floating point|
|`z`|`complex0`|Double-precision complex number|
|`I`|`int0`|Integer with a requested generated name|
|`D`|`double0`|Double with a requested generated name|
|`Z`|`complex0`|Complex number with a requested generated name|

Use `<==` to assign a value to an Aqualis variable.

```fsharp
ctx.ch.i <| fun x ->
    x <== 1
```

An F# `let` binding defines a constant. Here `a` is an `int` and `b` is a `double`; they cannot be assigned to with `<==`.

```fsharp
let a = 1
let b = 1.234
```

Assigning a decimal or complex value to an integer variable is an error. An integer can be assigned to a double variable, but a complex value cannot.

The scope of a variable starts inside the callback passed to `ctx.ch` and ends when indentation returns. The following code is invalid because the final assignment is outside the callback.

```fsharp
ctx.ch.i <| fun x ->
    x <== 1
    x <== 2
x <== 3 // x is not available here
```

Corrected version:

```fsharp
ctx.ch.i <| fun x ->
    x <== 1
    x <== 2
    x <== 3
```

Nest callbacks to define several variables.

```fsharp
ctx.ch.i <| fun x ->
    ctx.ch.i <| fun y ->
        x <== 1
        y <== 2
```

Both `x` and `y` are available in the two assignments. By contrast, `x` is out of scope in the second callback below.

```fsharp
ctx.ch.i <| fun x ->
    x <== 1
ctx.ch.i <| fun y ->
    x <== 1 // x is not available here
    y <== 2
```

When a nested callback reuses the same F# name, it shadows the outer name. The final output below refers to the outer `x`.

```fsharp
ctx.ch.i <| fun x ->
    x <== 1
    ctx.ch.i <| fun x ->
        x <== 2
    ctx.print.t x
```

Helpers can declare up to four variables at once, avoiding excessive nesting.

```fsharp
ctx.ch.ii <| fun (x,y) ->
    x <== 1
    y <== 2
```

`ii` means two integer variables.

```fsharp
ctx.ch.iiii <| fun (x,y,z,w) ->
    x <== 1
    y <== 2
    z <== 3
    w <== 4
```

Different types may be combined. Here `x` is an integer, `y` and `z` are doubles, and `w` is complex.

```fsharp
ctx.ch.iddz <| fun (x,y,z,w) ->
    x <== 1
    y <== 2.0
    z <== 3.0
    w <== 4.0+asm.uj*5.0
```

Specifiers must appear in the order `i` (integer), `d` (real), then `z` (complex). For example, `ctx.ch.iiz` is available, but `ctx.ch.izi` and `ctx.ch.zid` are not.

### Complex numbers

The following assigns $5-3j$ to `w`.

```fsharp
w <== 5.0-asm.uj*3.0
```

`asm.uj` is the imaginary unit. Complex variables expose these properties:

|Property|Meaning|
|---|---|
|`abs`|Absolute value|
|`re`|Real part|
|`im`|Imaginary part|
|`pha`|Phase|
|`pow`|Squared absolute value|

For example, assign the squared absolute value of `x` to `a` as follows:

```fsharp
a <== x.pow
```

## Console Output

[Back to top](#aqualis)

Use `ctx.print` to print strings and variable values.

```fsharp
ctx.print.s "Hello World!"
ctx.print.t x
```

Use the `++` operator to combine two or more variables, or strings and variables.

```fsharp
ctx.print.tt <| "aaa"++a++"bbb"++b
```

## Arithmetic Operations

[Back to top](#aqualis)

```fsharp
z <== x + y  // addition
z <== x - y  // subtraction
z <== x * y  // multiplication
z <== x / y  // floating-point division
z <== x ./ y // integer division; the fractional part is discarded
z <== x % y  // remainder
z <== -x     // negation
```

With `/`, `z` is floating point whether `x` and `y` are integers or doubles. With `./`, `x` and `y` are integers and the result is an integer.

## Aqualis Mathematical Functions

The following mathematical functions are available.

|Example|Meaning|
|---|---|
|`asm.uj`|Imaginary unit|
|`asm.pi`|Pi|
|`asm.abs(x)`|Absolute value of `x`|
|`asm.pow(x,y)`|`x` raised to the power `y`|
|`asm.exp(x)`|Exponential function|
|`asm.conj(x)`|Complex conjugate of `x`|
|`asm.sin(x)`|Sine|
|`asm.cos(x)`|Cosine|
|`asm.tan(x)`|Tangent|
|`asm.asin(x)`|Inverse sine|
|`asm.acos(x)`|Inverse cosine|
|`asm.atan(x)`|Inverse tangent, in the range $-\pi/2$ to $\pi/2$|
|`asm.atan2(y,x)`|Inverse tangent of $y/x$, in the range $-\pi$ to $\pi$|
|`asm.log(x)`|Natural logarithm|
|`asm.log10(x)`|Base-10 logarithm|
|`asm.sqrt(x)`|Square root|
|`asm.floor(x)`|Round down|
|`asm.ceil(x)`|Round up|
|`asm.toint(x)`|Convert floating point to integer|
|`asm.todouble(x)`|Convert integer to floating point|

### Hankel functions

#### Zeroth-order Hankel function of the second kind

Calculate $H^{(2)}_0(x)$ and receive the result as `h`:

```fsharp
asm.besselh0 x <| fun h ->
    ctx.print.t h
```

#### First-order Hankel function of the second kind

Calculate $H^{(2)}_1(x)$:

```fsharp
asm.besselh1 x <| fun h ->
    ctx.print.t h
```

## Arrays

[Back to top](#aqualis)

Aqualis supports one-, two-, and three-dimensional arrays. For example, the Aqualis type for a one-dimensional integer array is `int1`, and the type for a three-dimensional complex array is `complex3`.

### One-dimensional arrays

In `ctx.ch.i1`, `i` selects the element type (`d` and `z` are also available), `1` is the number of dimensions, `5` is the number of elements, and `a` is the F# variable name.

```fsharp
ctx.ch.i1 5 <| fun a ->
```

You may declare a dynamic array first and allocate it later.

```fsharp
ctx.ch.i01 <| fun a ->
    a.allocate(5)
    a.deallocate()
```

`allocate` reserves memory for the specified number of elements. `deallocate` releases it. After deallocation, the array cannot be used until it is allocated again.

- The element count may be an integer literal, an `int`, or an `int0`.
- `a.clear()` initializes all elements to zero. It can also be used with scalar variables.
- Aqualis array indices start at zero. For `a.size1` elements, valid indices are `0` through `a.size1-1`. Aqualis converts these to one-based indices in generated Fortran code.
- `a.size1` returns the number of elements.

```fsharp
ctx.ch.i1 5 <| fun a ->
    a[0] <== 5             // first element
    a[1] <== 10            // second element
    a[a.size1-1] <== 10    // last element
    a[5] <== 10            // error: out of range
    a[-1] <== 10           // error: out of range
```

### Two-dimensional arrays

A two-dimensional array represents values arranged in rows and columns, for example an image or an electric-field distribution on a plane.

```fsharp
ctx.ch.i2 (3,5) <| fun a ->
```

- Use `a.clear()` to initialize every element to zero.
- Access an element with syntax such as `a[1,2]`.
- `a.size1` and `a.size2` return the sizes of the first and second dimensions.

### Three-dimensional arrays

```fsharp
ctx.ch.i3 (3,4,5) <| fun a ->
```

### Array slices

The following element-wise operation on arrays `x`, `y`, and `z`:

```fsharp
ctx.iter.num z.size1 <| fun i ->
    z[i] <== x[i] - y[i]
```

can be written as follows. The same applies to two- and three-dimensional arrays.

```fsharp
z <== x - y
```

You can also specify a range. To operate only on indices 1 through 3:

```fsharp
z[(1,3)] <== x[(1,3)] - y[(1,3)]
```

`()` selects all elements in a dimension. For example, the following operates on every element in column 4 of a two-dimensional array.

```fsharp
z[(),4] <== x[(),4] - y[(),4]
```

## Conditional Branches

[Back to top](#aqualis)

There are three basic forms.

### Pattern 1

Run `code 1` when `condition 1` is true.

```fsharp
ctx.br.if1 (condition1) <| fun () ->
    (code1)
```

### Pattern 2

Run `code 1` when `condition 1` is true; otherwise run `code 2`.

```fsharp
ctx.br.if2 (condition1)
<| fun () ->
    (code1)
<| fun () ->
    (code2)
```

### Pattern 3

Use `ctx.br.branch` for an `if`/`else if` chain.

```fsharp
ctx.br.branch <| fun b ->
    b.IF (condition1) <| fun () ->
        (code1)
    b.IF (condition2) <| fun () ->
        (code2)
    b.IF (condition3) <| fun () ->
        (code3)
```

Add `b.EL` for a final `else` branch.

```fsharp
ctx.br.branch <| fun b ->
    b.IF (condition1) <| fun () ->
        (code1)
    b.IF (condition2) <| fun () ->
        (code2)
    b.IF (condition3) <| fun () ->
        (code3)
    b.EL <| fun () ->
        (code4)
```

Any number of `b.IF` branches may be added. Branches can also be nested; use different branch-variable names at each level.

```fsharp
ctx.br.branch <| fun b1 ->
    b1.IF (condition1A) <| fun () ->
        (code1A)
    b1.IF (condition2) <| fun () ->
        ctx.br.branch <| fun b2 ->
            b2.IF (condition2A) <| fun () ->
                (code2A)
            b2.IF (condition2B) <| fun () ->
                (code2B)
    b1.IF (condition1B) <| fun () ->
        (code1B)
    b1.EL <| fun () ->
        (code1C)
```

### Conditions

|Expression|Meaning|
|---|---|
|`x.>y`|`x` is greater than `y`|
|`x.<y`|`x` is less than `y`|
|`x.>=y`|`x` is greater than or equal to `y`|
|`x.<=y`|`x` is less than or equal to `y`|
|`x.=y`|`x` equals `y`|
|`x.=/y`|`x` does not equal `y`|

Combine conditions with `And` and `Or`.

```fsharp
And [x.<y; y.<z]
Or [x.<y; y.<z]
```

The first expression can also be written as a chained comparison.

```fsharp
x.<y.<z
```

## Loops

[Back to top](#aqualis)

The following repeats the body while integer variable `i` increases from 1 through 10. Indentation determines the loop body.

```fsharp
ctx.iter.range (1, 10) <| fun i ->
```

Here `aaa` is printed ten times, then `bbb` is printed once after the loop.

```fsharp
ctx.iter.range (0, 9) <| fun i ->
    ctx.print.s "aaa"
ctx.print.s "bbb"
```

The following two loops are equivalent.

```fsharp
ctx.iter.range (0, n-1) <| fun i ->
    ctx.print.t i
```

```fsharp
ctx.iter.num n <| fun i ->
    ctx.print.t i
```

Both of the following assign 1 to every element of `a`.

```fsharp
ctx.iter.range (0, a.size1-1) <| fun n ->
    a[n] <== 1
```

```fsharp
ctx.iter.num a.size1 <| fun n ->
    a[n] <== 1
```

For all elements of an array, `foreach` is more concise.

```fsharp
a.foreach <| fun n ->
    a[n] <== n
```

Loops may be nested.

```fsharp
ctx.iter.num 5 <| fun i ->
    ctx.iter.num 10 <| fun j ->
        ctx.print.tt <| i++j
```

Use a tuple with `foreach` to visit every element of a two-dimensional array.

```fsharp
a.foreach <| fun (i,j) ->
    a[i,j] <== i*j
```

Use `foreach` for order-independent operations. For ordinary matrices and tensors the first index varies fastest in Fortran, C99 and JavaScript, and the last index varies fastest in Python. The callback always receives `(i,j)` or `(i,j,k)`. Use nested `ctx.iter.num` loops when order matters.

`ctx.iter.loop` creates an infinite loop. `ex` exits the loop, and `i` is its counter.

```fsharp
ctx.iter.loop <| fun (ex,i) ->
    ctx.print.s "aaa"
    x <== x - i*i
    ctx.br.if1 (i.>100) <| fun () ->
        ex() // exit here
```

Use `whiledo` to repeat while a condition remains true.

```fsharp
ctx.iter.whiledo (condition) <| fun ex ->
    (code)
```

Use `ctx.iter.list` to process each item in a list.

```fsharp
ctx.iter.list [x;y;z] <| fun v ->
    ctx.print.t v
```

This is equivalent to:

```fsharp
ctx.print.t x
ctx.print.t y
ctx.print.t z
```

## Expressions and Functions

[Back to top](#aqualis)

### Let bindings

An F# `let` binding can define constants, expressions, and functions.

### Constants

The following binds the name `x` to the constant 1. This is not an Aqualis variable, and `<==` cannot assign another value to it.

```fsharp
let x = 1
```

### Expressions

The following binds `x` to the expression `y+z` rather than to a single evaluated value. If `y` or `z` changes, evaluating `x` reflects the new value.

```fsharp
y <== 1
z <== 1
let x = y + z
ctx.print.t x // 2
y <== 2
ctx.print.t x // 3
```

### Single-argument functions

Define a function that adds 1 to `x` as follows. Parentheses around the argument are optional.

```fsharp
let f(x) = x + 1
let f x = x + 1
```

Without a type annotation, F# may infer a type that is incompatible with an Aqualis variable.

```fsharp
let f x = x + 1
ctx.ch.ii <| fun (a,b) ->
    a <== 1
    b <== f a
    ctx.print.t b
```

Specify the Aqualis type when inference is insufficient.

```fsharp
let f (x:int0) = x + 1
ctx.ch.ii <| fun (a,b) ->
    a <== 1
    b <== f a
    ctx.print.t b
```

Similarly, annotate an array argument when defining a function that accesses it.

```fsharp
let f (x:int1) = x[0]
```

### Multiple-argument functions

This function takes one tuple containing two values:

```fsharp
let f(x:double0,y:double0) = x - y
a <== f(b,c)
```

This curried form takes two arguments separately:

```fsharp
let f (x:double0) (y:double0) = x - y
a <== f b c
```

A long function body may continue on indented lines.

```fsharp
let f (x:int0) (y:double0) =
    3 * x - 4 * y
w <== f p q
```

The body may contain local `let` bindings.

```fsharp
let f (x:int0) (y:double0) =
    let a = 3
    let b = 4
    a * x - b * y
w <== f p q
```

The following two functions perform the same operation; the only difference is the type of their arguments.
```fsharp
let f(a:double0, b:int0) =
    a <== b + 1
let f(a:double0, b:double0) =
    a <== b + 1
```
If you define a single function as shown below, you can pass both `int0` and `double0` values to the `b` argument.
```fsharp
let inline f(a:double0, b:#IReal0) =
    a <== b.ToDouble0 + 1
```
`IReal0` is an interface that represents real numbers. Therefore, specifying a variable of type `complex0` for the argument `b` will result in an error.

The following three functions perform the same operation; they differ only in the types of their arguments.
```fsharp
let f(a:complex0, b:int0) =
    a <== b + 1
let f(a:complex0, b:double0) =
    a <== b + 1
let f(a:complex0, b:complex0) =
    a <== b + 1
```
If you define a single function as shown below, you can pass `int0`, `double0`, or `complex0` as the argument `b`.
```fsharp
let inline f(a:complex0, b:#INum0) =
    a <== b.ToComplex0 + 1
```
`INum0` is an interface that represents numeric values.

### Higher-order functions 1

Functions can be passed as arguments.

```fsharp
let f(x:int0,g:int0->double0) = g x
let h (x:int0) = x - 1.2
a <== f(b,h)
```

`int0->double0` means a function that accepts an `int0` and returns a `double0`.

### Higher-order functions 2

```fsharp
let f(x:int0,y:int0,g:(int0*int0)->int0) = g (x,y)
let h (x:int0,y:int0) = x - y
a <== f(b,c,h)
```

`(int0*int0)->int0` means a function that accepts an `(int0*int0)` tuple and returns an `int0`.

### Higher-order functions 3

```fsharp
let f (x:int0) (y:int0) (g:int0->int0->int0) = g x y
let h (x:int0) (y:int0) = x - y
a <== f b c h
```

`int0->int0->int0` means a function that accepts two `int0` arguments and returns an `int0`. The named function can also be written explicitly as a lambda.

```fsharp
let h = fun (x:int0) (y:int0) -> x - y
```

If it is used only once, pass the anonymous function directly.

```fsharp
a <== f b c (fun (x:int0) (y:int0) -> x - y)
```

The same expression can be written with the reverse-pipe operator.

```fsharp
a <== f b c <| fun (x:int0) (y:int0) -> x - y
```

Loops such as `ctx.iter.range` and branches such as `ctx.br.if1` are also higher-order functions.

### Functions that return functions

This function returns another function that adds `n` to its argument.

```fsharp
let f (n:int) = (fun (x:int0) -> x + n)
let g = f 4
ctx.print.t (g 1) // 5
```

The equivalent curried definition is:

```fsharp
let f (n:int) (x:int0) = x + n
let g = f 4
ctx.print.t (g 1) // 5
```

Although `f` is declared with two arguments, `f 4` supplies only one. The result acts as a function waiting for `x`. This is called currying.

For example:

```fsharp
ctx.iter.num 10 <| fun i ->
    ctx.print.t i
```

can be partially applied as follows:

```fsharp
let loop10 = ctx.iter.num 10
loop10 <| fun i ->
    ctx.print.t i
```

This defines a reusable loop with a fixed iteration count.

## File I/O

[Back to top](#aqualis)

### Writing files

Write values to `test.dat` as follows:

```fsharp
ctx.ch.id <| fun (x,y) ->
    x <== 1
    y <== 2.0
    ctx.io.fileOutput "test.dat" <| fun wr ->
        wr.t "aaa"       // write a string
        wr.t x           // write one variable
        wr.tt <| x++y    // write multiple values separated by tabs
```

The following is invalid because `x` and `y` are F# constants rather than Aqualis variables.

```fsharp
let x = 1
let y = 2.0
ctx.io.fileOutput "test.dat" <| fun wr ->
    wr.tt <| x++y
```

Several files may be open at once. Give each writer a different name.

```fsharp
ctx.ch.id <| fun (x,y) ->
    x <== 1
    y <== 2.0
    ctx.io.fileOutput "test1.dat" <| fun wr1 ->
        ctx.io.fileOutput "test2.dat" <| fun wr2 ->
            wr1.t x
            wr2.t x
```

An integer Aqualis variable may be included in a file name.

```fsharp
ctx.ch.i <| fun n ->
    n <== 4
    ctx.io.fileOutput ("test"++n++".dat") <| fun wr -> // test00004.dat
```

### Reading files

Given a `test.dat` file containing:

```text
           3    -1.230000000000000E+001
```

read its two values as follows:

```fsharp
ctx.ch.id <| fun (x,y) ->
    ctx.io.fileInput "test.dat" <| fun rd ->
        rd <| x++y
```

### Binary files and array persistence

Open binary files with `ctx.io.binfileOutput` or `ctx.io.binfileInput`, write values with `wr.b`, and read them with `rd.b`. Read values in the same order and types used when writing. `ctx.io.save_text` (text), `ctx.io.save` (binary), and `ctx.io.load` also save and load complete arrays or scalars.

```fsharp
ctx.ch.d <| fun value ->
    value <== 1.5
    ctx.io.binfileOutput "value.bin" <| fun wr ->
        wr.b value
```

## Linear Algebra

[Back to top](#aqualis)

### One system of simultaneous equations

Solve

$$
A\boldsymbol{x}=\boldsymbol{b}.
$$

`A` is a two-dimensional array and $\boldsymbol{b}$ is a one-dimensional array. For example:

$$
\begin{align}
A &= \begin{bmatrix}1&2\\3&4\end{bmatrix},
&\boldsymbol{b} &= \begin{bmatrix}5\\6\end{bmatrix}.
\end{align}
$$

Initialize the arrays using zero-based Aqualis indices.

```fsharp
A[0,0] <== 1.0
A[0,1] <== 2.0
A[1,0] <== 3.0
A[1,1] <== 4.0
b[0] <== 5.0
b[1] <== 6.0
```

Then solve the system in place:

```fsharp
ctx.la.solve_simuleq(A,b)
```

The solution $A^{-1}\boldsymbol{b}$ is written back to `b`. For this example, $x_1=-4$ and $x_2=4.5$.

Complete example:

```fsharp
//#############################################################################
// Test: simultaneous equation
let projectname = "test_simuleq"
let version = "1.0.0"
//#############################################################################
 
let outputdir = @"C:\home\work"

#r "nuget: Aqualis, 188.1.6"
 
open Aqualis
 
Compile [Fortran] outputdir projectname version <| fun ctx ->
    ctx.ch.d2 (2,2) <| fun A ->
        ctx.ch.d1 2 <| fun b ->
            A[0,0] <== 1.0
            A[0,1] <== 2.0
            A[1,0] <== 3.0
            A[1,1] <== 4.0
            b[0] <== 5.0
            b[1] <== 6.0
            ctx.la.solve_simuleq(A,b)
            b.foreach <| fun i -> ctx.print.tt <| i++b[i]
```

### Multiple systems with the same coefficient matrix

For systems

$$
\begin{align}
A\boldsymbol{x}_1 &= \boldsymbol{b}_1\\
A\boldsymbol{x}_2 &= \boldsymbol{b}_2\\
&\vdots\\
A\boldsymbol{x}_N &= \boldsymbol{b}_N,
\end{align}
$$

place $\boldsymbol{b}_1,\ldots,\boldsymbol{b}_N$ in the two-dimensional array `b`, then call:

```fsharp
ctx.la.solve_simuleqs(A,b)
```

The solutions $A^{-1}\boldsymbol{b}_1,\ldots,A^{-1}\boldsymbol{b}_N$ are written back to `b`.

## OpenMP

[Back to top](#aqualis)

### Basics

The following parallelizes a `ctx.iter.num` loop.

```fsharp
ctx.omp.parallelize <| fun pctx ->
    pctx.iter.num 12 <| fun i ->
        // this body is parallelized
```

Values of `i` are assigned across CPU threads and processed concurrently. To request a specific thread count, use `parallelize_th`.

```fsharp
ctx.omp.parallelize_th 6 <| fun pctx -> // six threads
    pctx.iter.num 12 <| fun i ->
        // this body is parallelized
```

Without an explicit count, the compiler/runtime selects the available CPU thread count.

### Private variables

The counter of a parallel loop is generated as a thread-private variable automatically. Updating a shared variable as temporary working storage creates a data race, so use the loop counter directly whenever possible.

```fsharp
ctx.ch.i <| fun sum ->
    sum <== 0
    ctx.ch.i1 10000 <| fun a ->
        ctx.omp.parallelize <| fun pctx ->
            pctx.iter.num 10000 <| fun i ->
                a[i] <== i+1
        ctx.iter.num 10000 <| fun i ->
            sum <== sum + a[i]
        ctx.print.t sum
```

Only the array writes are parallelized here; accumulation into the shared variable `sum` occurs outside the parallel region. To parallelize an accumulation, use `ctx.omp.reduction` or `ctx.omp.reduction_th`.

## OpenACC

### Basics

The basic form resembles OpenMP, but the thread count cannot be specified. OpenACC generation is supported only for Fortran and C99.

```fsharp
ctx.oacc.parallelize <| fun pctx ->
    pctx.iter.num 12 <| fun i ->
        // this body is parallelized
```

OpenACC runs the parallelized section on an accelerator such as a GPU. The current public API does not provide the old `ctx.ch.copyin_*` and `ctx.ch.copyout_*` helpers; do not use those legacy calls.

## Class Definition Example

[Back to top](#aqualis)

The following defines `testClass1`. For generated Fortran and C code, fields are implemented with a structure and methods are expanded inline.

```fsharp
/// <summary>
/// testClass1
/// </summary>
type testClass1(sname_,name,ctx:Aqualis) =
    inherit structureValue(sname_,name,ctx)
    /// Class name
    static member sname = "testClass1"
    /// Metadata used to wrap an existing generated variable as testClass1
    static member Descriptor : StructureDescriptor<testClass1> =
        { StructureName = testClass1.sname
          Wrap = fun (n,targetContext) -> testClass1(testClass1.sname,n,targetContext) }
    /// Constructor
    new(name,ctx:Aqualis) =
        ctx.str.reg(testClass1.sname,name)
        testClass1(testClass1.sname,name,ctx)
    /// Field 1
    member public __.n1 = ctx.str.i0(sname_,name,"x1")
    /// Field 2
    member public __.x1 = ctx.str.d0(sname_,name,"y1")
    /// Field 3
    member public __.z1 = ctx.str.z0(sname_,name,"x2")
```

No array-specific derived class is required. The same `Descriptor` creates one-, two-, and three-dimensional arrays.

### Usage

```fsharp
Compile [Fortran] outputdir projectname version <| fun ctx ->
    // Create a testClass1 value named u
    let u = testClass1("u",ctx)
    // Access a field as variableName.fieldName
    u.n1 <== 1
    u.x1 <== 2.0
    u.z1 <== 3.0+asm.uj*4.0
    ctx.print.tt <| u.n1 ++ u.x1 ++ u.z1
    
    // Create a one-dimensional testClass1 array named v
    let v = structureArray1<testClass1>(testClass1.Descriptor,"v",0,ctx)
    // Allocate memory for ten elements
    v.allocate(10)
    // Access array elements
    v.foreach <| fun i ->
        v[i].n1 <== 1
        v[i].x1 <== 2.0
        v[i].z1 <== 3.0+asm.uj*4.0
        ctx.print.tt <| v[i].n1 ++ v[i].x1 ++ v[i].z1

    // Fixed-size two- and three-dimensional arrays
    let matrix = structureArray2<testClass1>(testClass1.Descriptor,"matrix",3,4,ctx)
    let tensor = structureArray3<testClass1>(testClass1.Descriptor,"tensor",2,3,4,ctx)
    matrix[1,2].x1 <== 1.0
    tensor[0,1,2].z1 <== 2.0
```

## Symbolic Differentiation

[Back to top](#aqualis)

Aqualis can calculate the derivative $g(x)=\mathrm{d}f(x)/\mathrm{d}x$ algebraically. For

$$
\begin{align}
f(x)&=2x^2+3x,\\
g(x)&=\frac{\mathrm{d}f(x)}{\mathrm{d}x},
\end{align}
$$

write:

```fsharp
ctx.ch.d <| fun x ->
    // Function f
    let f(x:double0) = 2*x*x+3*x
    // Derivative of f with respect to x
    let g(x:double0) = asm.diff(f x,x)
    
    // Verify the derivative
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (4*x+3)
```

Expressions containing functions can also be differentiated. For

$$
\begin{align}
f(x)&=2x\sin(3x),\\
g(x)&=\frac{\mathrm{d}f(x)}{\mathrm{d}x},
\end{align}
$$

use:

```fsharp
ctx.ch.d <| fun x ->
    let f(x:double0) = 2*x*asm.sin(3*x)
    let g(x:double0) = asm.diff(f x,x)
    
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (2*asm.sin(3*x)+6*x*asm.cos(3*x))
```

Another example is

$$
\begin{align}
f(x)&=\frac{2\sin(3x)}{\sqrt{x^2+1}},\\
g(x)&=\frac{\mathrm{d}f(x)}{\mathrm{d}x}.
\end{align}
$$

```fsharp
ctx.ch.d <| fun x ->
    let f(x:double0) = 2*asm.sin(3*x)/asm.sqrt(x*x+1)
    let g(x:double0) = asm.diff(f x,x)
    
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (6*asm.cos(3*x)/asm.sqrt(x*x+1) - 2*x*asm.sin(3*x)/asm.pow(x*x+1,1.5))
```

### Differentiating a series

For

$$
\begin{align}
f(x)&=2\sum_{i=1}^{5}(ix^2+1),\\
g(x)&=\frac{\mathrm{d}f(x)}{\mathrm{d}x},
\end{align}
$$

use `asm.dSum`:

```fsharp
ctx.ch.d <| fun x ->
    let f(x:double0) = 2*(asm.dSum (1,5) <| fun i -> i*x*x+1)
    let g(x:double0) = asm.diff(f x,x)
    
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (2*(asm.dSum (1,5) <| fun i -> 2*i*x))
```

Differentiating an expression containing a series may cause the same series to be evaluated repeatedly. The next expression contains the series twice in its expanded derivative.

$$
\begin{align}
f(x)
&=\frac{\displaystyle\left[2x+\sum_{i=1}^{5}(ix^2+1)\right]^2}{x+1},\\
g(x)
&=\frac{\mathrm{d}f(x)}{\mathrm{d}x}\\
&=\frac{\displaystyle 2\left[2x+\sum_{i=1}^{5}(ix^2+1)\right]
\left[2+\sum_{i=1}^{5}(2ix)\right]}{x+1}
-\frac{\displaystyle\left[2x+\sum_{i=1}^{5}(ix^2+1)\right]^2}{(x+1)^2}.
\end{align}
$$

```fsharp
ctx.ch.d <| fun x ->
    let f(x:double0) = asm.pow(2*x+(asm.dSum (1,5) <| fun i -> i*x*x+1),2)/(x+1)
    let g(x:double0) = asm.diff(f x,x)
    
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (2*(2*x+(asm.dSum (1,5) <| fun i -> i*x*x+1))*(2+(asm.dSum (1,5) <| fun i -> 2*i*x))/(x+1)-asm.pow(2*x+(asm.dSum (1,5) <| fun i -> i*x*x+1),2)/asm.pow(x+1,2))
```

Use `asm.iLet`, `asm.dLet`, or `asm.zLet` to save a calculated expression in a temporary variable and reuse it. Use `iLet` for integer expressions, `dLet` for real expressions, and `zLet` for complex expressions.

```fsharp
ctx.ch.d <| fun x ->
    let f(x:double0) =
        asm.dLet (asm.dSum (1,5) <| fun i -> i*x*x+1) <| fun tmp ->
            asm.pow(2*x+tmp,2)/(x+1)
    let g(x:double0) = asm.diff(f x,x)
    
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        // Evaluate the series and save it in a temporary variable
        (f x).eval()
        ctx.print.tt <| x ++ (g x)
```

### Differentiating with respect to array elements

```fsharp
let N = 100
ctx.ch.d1 N <| fun x ->
ctx.ch.d1 N <| fun y ->
    // Function f
    let f(x:double1) = 2*(asm.dSum (1,N) <| fun i -> i*asm.pow(x[i],2)+1)
    // Derivative of f with respect to x[j]
    let g(x:double1,j:int0) = asm.diff(f x,x[j])
    // Initialize x
    ctx.iter.num N <| fun i ->
        x[i] <== 0.1*i
    // Calculate y[i] = df/d(x[i])
    ctx.iter.num N <| fun j ->
        y[j] <== g (x,j)
    // Verify the derivative
    ctx.iter.num N <| fun j ->
        ctx.print.tt <| j ++ y[j] ++ (2*j*2*x[j])
```

## Generated Outputs and Diagnostics

[Back to top](#aqualis)

### Inspecting diagnostics

`CompileWithDiagnostics` accepts the same arguments as `Compile` and returns `OutputFiles` (generated file paths) and `Diagnostics` (including warnings). Use it to handle diagnostics in F# code. `Compile` prints collected diagnostics to standard error.

```fsharp
let result =
    CompileWithDiagnostics [C99] outputdir projectname version <| fun ctx ->
        ctx.print.s "Hello"

for diagnostic in result.Diagnostics do
    printfn "%s: %s" diagnostic.Code diagnostic.Message
```

With `CompileWithDiagnosticPolicy`, modify `DiagnosticPolicy.defaults` to treat warnings as errors or set the maximum number of collected diagnostics. Error diagnostics, or warnings under a warnings-as-errors policy, raise `AqualisCompilationException` and prevent publication of the generated output.

### Managing generated files

After a successful `Compile`-family call, Aqualis creates a per-project `.aqualis-generated-<project>.json` manifest in the output directory. A later run for the same project removes files listed in the previous manifest that are no longer generated. Unrelated files remain. If a managed file was edited after the previous run, generation stops instead of overwriting or deleting that edit. Files that existed before the first manifest was created are not automatically claimed. Avoid running multiple generator processes against the same output directory concurrently.

## Advanced Numerical Computation

[Back to top](#aqualis)

### FFT and interpolation

`ctx.fft1` and `ctx.fft2` provide forward and inverse FFTs for one- and two-dimensional complex arrays. Pass a plan name, input array, and output array to `fft` or `ifft`. The same array may be used for input and output. Generated Fortran and C99 code uses FFTW3, which must be available when compiling and running that code. Generated Python code uses NumPy's FFT.

```fsharp
ctx.ch.z1 128 <| fun signal ->
    ctx.fft1.fft("forward_plan", signal, signal)
    ctx.fft1.ifft("inverse_plan", signal, signal)
```

`ctx.interpolate.linearDouble(id, dataX, dataY)` and `linearComplex` interpolate linearly between samples. Provide at least two strictly increasing, distinct, finite `dataX` values and a `dataY` list of the same length. `splineDouble()` and `splineComplex(isComplex)` create cubic spline interpolators. Queries outside the sample range are errors.

### Linear algebra and optimization

Besides the simultaneous equation solvers described above, `ctx.la` offers LAPACK-backed inverse, determinant, rank, singular value decomposition, eigenvalue, and least-squares operations. Real and complex overloads and argument shapes vary by operation. Running the generated code requires the corresponding LAPACK/BLAS libraries. `ctx.optimization` offers gradient descent, conjugate-gradient, Newton, and quasi-Newton minimization. Supply an objective function and, as required by the method, its gradient or Hessian.

### OpenMP reductions

Use `ctx.omp.reduction` to accumulate a shared scalar in a parallel loop. Supported operators are `"+"`, `"-"`, and `"*"`; `reduction_th` also specifies a thread count. OpenMP generation is available for Fortran and C99.

```fsharp
ctx.ch.i <| fun total ->
    total <== 0
    ctx.omp.reduction(total, "+") <| fun pctx ->
        pctx.iter.num 100 <| fun i ->
            total <== total + i
```

## Data Visualization

[Back to top](#aqualis)

`graph1d.makeGraph` creates a one-dimensional SVG graph from numerical data. `plot2d.Plot` reads gridded real or complex data and produces a color-mapped 24-bit BMP image. `plot2d` supports automatic or manual color ranges, gradients, and views of complex quantities such as phase or magnitude. These are F# APIs for visualizing numerical results.

## Web Content Generation

[Back to top](#aqualis)

### HTML, JavaScript, and PHP

`HTML`, `HTMLSequenceDiagram`, `JavaScript`, and `PHP` are available generation targets. `ctx.html` builds HTML elements, forms, tables, mathematical displays, figures, and animations. `ctx.php` handles PHP variables, branches, and JSON input/output; form input is also available through `ctx.form`. Choose the Web APIs appropriate for the selected target.

### Grouping SVG shapes

`figure.group (dx,dy) code` emits shapes inside `<g transform="translate(dx,dy)">`. Coordinates increase to the right and down; translations use SVG coordinate units. Groups can be nested and do not affect subsequent siblings. The existing polyline method is named `polyLine`.

```fsharp
ctx.html.fig position.Origin <| fun (f,_) ->
    let pen = Style[stroke.color "#000000";stroke.width 4.430874]
    f.group (0.017927,0.) <| fun () ->
        f.line pen (position(753.248553,459.256588)) (position(753.248553,20.600078))
        f.polygon (Style[stroke.color "#000000";fill.color "#000000";stroke.width 1.476958])
            [position(760.893850,44.701841);position(753.248553,16.169204);position(745.603256,44.701841)]
        f.polyLine (Style[stroke.color "#0000ff";stroke.width 4.430874;fill.color "none"])
            [for i in 0..100 ->
                let x = float i * 10.
                position(x,200.+100.*sin(x/100.))]
```

The existing `html.fig` runs its callback twice: once to measure the bounds and again to emit SVG. Group translations participate in bounds collection. Keep callbacks limited to drawing and related calculations, avoiding side effects such as file writes or counter updates. Use `figFixed` below to preserve an explicit position, display size, and viewBox.

When constructing `figure` directly, supply an enclosing-element writer to emit groups: `figure(html.taga, fun (tag,attributes) code -> html.tagb (tag,attributes) code)`. The original single-writer constructor remains available for ungrouped figures and bounds collection.

### Fixed coordinates and pixel tiles

`html.figFixed(position,width,height)` specifies the SVG position and display size in CSS pixels, relative to its containing positioned HTML element. Its callback runs once. It performs no bounds collection, padding, or coordinate correction. The default viewBox is `0 0 width height`, making one internal coordinate unit equal to one CSS pixel.

```fsharp
ctx.html.figFixed(position(40.,80.),900.,650.) <| fun f ->
    let values = [[0;1;0];[1;0;1]]
    f.pixelGrid(position(20.,30.),24.,values,PixelColor.binary("#000000","#ffffff"),
                style=Style[stroke.color "#777777";stroke.width 1.])
    f.pixelGrid(position(140.,30.),20.,[[0;128;255];[64;192;32]])
    f.pixelGrid(position(260.,30.),20.,[[(255,0,0);(0,128,255)]],PixelColor.rgb,gap=2.)
    f.pixelGrid(position(20.,120.),24.,values,PixelColor.binary("none","#ff00ff"),
                style=Style[fill.opacity 0.2])
```

`pixelGrid` takes a top-left coordinate and the side length of a square pixel. Lists represent rows from top to bottom and values from left to right. Rows must have equal lengths; empty images emit no tiles. The optional `gap` is the space between adjacent tiles, defaults to zero, and adds no outer spacing.

Without a color mapper, values are 8-bit integers (0 black, 255 white). `PixelColor.gray` maps real values in [0,1], `PixelColor.rgb` maps 8-bit RGB triples, and `PixelColor.binary` maps 0 and 1 to specified colors. A custom `value -> CSS color string` function supports other value types. Values are never automatically normalized. `style` controls borders and opacity; each pixel's mapped color supplies its fill. The method emits SVG rectangles and creates no raster files.

For a different internal coordinate system, explicitly pass `figFixed(...,viewBox=(vx,vy,vw,vh),aspectRatio=SvgAspectRatio.Meet)`. `Stretch` (the default) fits both dimensions independently, `Meet` centers the viewBox while preserving its aspect ratio, and `Slice` covers the display rectangle. An explicit viewBox changes how geometry and stroke widths map to the display.

### Fractional dimensions, IDs, and numeric paths

Legacy calls such as `f.rect style position width height` remain available. Tuple-form overloads accept fractional dimensions and optional IDs.

```fsharp
ctx.html.figFixed(position(40.,80.),900.,650.) <| fun f ->
    let pen = Style[stroke.color "#2463ad";stroke.width 1.5;fill.color "none"]
    f.rect(pen,position(10.25,20.5),45.5,30.25,id="frame")
    f.ellipse(pen,position(120.,70.),20.5,35.25,id="oval")
    f.circle(pen,position(180.,70.),12.5)
    f.arc(pen,position(180.,140.),30.,0.,3.*System.Math.PI/2.,id="circular-arc")
    f.line(pen,position(10.,10.),position(40.,20.),id="ray")
    f.polygon(pen,[position(200.,10.);position(220.,30.);position(180.,30.)],id="triangle")
    f.polyline(pen,[position(10.,100.);position(30.,120.);position(60.,105.)],id="wave")
    f.grid(pen,position(250.,20.),3,2,20.5,20.5)
    f.curve(pen,0.,2.*System.Math.PI,100,(fun t -> position(20.+40.*t,220.-30.*sin t)))
    f.path(pen,[SvgPathCommand.MoveTo(position(350.,20.));
                SvgPathCommand.ArcTo(20.,30.,0.,false,true,position(390.,20.))],id="arc")
    f.path(Style[{Key="visibility";Value="hidden"}],[],id="animated-arc")
```

`arc(style,center,radius,startAngle,endAngle,?id)` draws a circular arc from its center, radius, and endpoint angles using SVG `A` commands, always counterclockwise. Angles are radians: 0 points right and π/2 points up. Figure coordinates still increase rightward and downward; points on the circle are `(center.x+radius*cos θ,center.y-radius*sin θ)`. An end angle below the start angle wraps through zero counterclockwise. Angle differences wrap modulo 2π: equal angles draw no arc, while a nonzero whole number of turns draws one circle using two `A` commands. The path stays open; the supplied style controls fill and stroke. The radius must be finite and nonnegative, and angles and their difference must be finite. The curried form `f.arc style center radius (startAngle,endAngle)` is also available. Bounds are measured automatically in `html.fig`, so no explicit `bounds` are needed. Groups and `figFixed` are supported.

`grid` draws each shared cell boundary once. `curve` samples an evenly divided parameter interval, including both endpoints, using a function that returns drawing coordinates. It does not flip axes or rescale coordinates. Use `stroke.dasharrayFloat [3.5;2.25]` for fractional dash lengths.

`SvgPathCommand` provides absolute `MoveTo`, `LineTo`, `CubicTo`, `QuadraticTo`, `ArcTo`, and `Close` commands. An empty list creates an empty path element for animation. For nonempty paths in bounds-based `html.fig`, supply `bounds={Left=...;Top=...;Right=...;Bottom=...}` enclosing the entire path in local coordinates. Bounds are unnecessary in `figFixed`.

### Connected paths with records and callbacks

Inside `f.path (strokeColor,fillColor) code`, record-based arcs and lines append segments to one SVG path. Open `Aqualis.FigurePath` to use the following syntax. `FigurePath.Arc` and `FigurePath.Line` are separate from the existing animated `Aqualis.Arc` and `Aqualis.Line` types.

```fsharp
open Aqualis.FigurePath

ctx.html.figFixed(position.Origin,60.,40.,viewBox=(-20.,-20.,60.,40.)) <| fun f ->
    f.path ("#231815","none") <| fun () ->
        f.arc {Center=position(0.,0.);Radius=D 10.;StartAngle=D 0.;EndAngle=asm.pi} <| fun (p1,p2) ->
            f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun (q1,q2) ->
                f.close()
```

This produces one `path` element with `M 10 0 A 10 10 0 0 0 -10 0 L -9 0 Z`. Each callback receives the start and end of its own segment as a `position * position` tuple. The next segment's start coordinates must equal the current endpoint; using `p2` directly preserves the connection. Arcs always run counterclockwise, and angles are radians. Centers use `position`; radius and angle values are `double0` expressions that must simplify to finite constants. Runtime variable expressions are unsupported.

`f.close()` joins the current endpoint to the path's original starting point using SVG `Z`. The current point then becomes that starting point, so any further segment must start there. Closing an empty path or repeating `close()` without adding a segment has no effect. Calls outside an `f.path` scope are rejected.

Bounds-based `html.fig` measures all segments automatically. Groups can translate the whole path or individual segments; callbacks receive endpoints in the group's local coordinates. Groups within a path translate command coordinates to retain a single path. Empty scopes emit nothing. If a callback throws, its path commands and bounds are discarded. Path scopes cannot nest on the same `figure`, and record-based `arc` and `line` calls require an active scope. Paths are not closed automatically. Existing style-based arc/line methods and command-list paths remain available.

### Projecting three-dimensional shapes

`figure.line3D`, `polygon3D`, and `circle3D` project 3D coordinates into figure coordinates using the same `Setting3D` as `gensvg.fs`. Coordinates are floating-point `(x,y,z)` tuples, and drawing attributes use the usual `Style`.

```fsharp
let projection =
    { DirX=30.; DirY=150.; DirZ=90.
      ScaleX=1.; ScaleY=1.; ScaleZ=1. }

ctx.html.figFixed(position.Origin,400.,300.) <| fun f ->
    let pen = Style[stroke.color "#2463ad";stroke.width 1.5;fill.color "none"]
    f.group (200.,180.) <| fun () ->
        f.line3D(pen,(0.,0.,0.),(80.,0.,0.),projection,id="x-axis")
        f.polygon3D(pen,[(0.,0.,0.);(80.,0.,0.);(80.,50.,0.);(0.,50.,0.)],projection)
        f.circle3D(pen,(40.,25.,30.),8.,projection)
        f.circle3D(pen,(40.,25.,60.),12.,(0.,270.),projection,id="arc-3d")
        f.circle3Dxy(pen,(40.,25.,0.),20.,64,projection,id="circle-xy")
        f.circle3Dyz(pen,(40.,25.,0.),20.,64,projection,id="circle-yz")
        f.circle3Dzx(pen,(40.,25.,0.),20.,64,projection,id="circle-zx")
```

`DirX`, `DirY`, and `DirZ` specify each projected axis direction in degrees. `ScaleX`, `ScaleY`, and `ScaleZ` specify axis scales; zero and negative scales are supported. Projection uses `X = Σ Scale_i * coordinate_i * cos(Dir_i)` and `Y = -Σ Scale_i * coordinate_i * sin(Dir_i)`. The 3D origin maps to figure coordinate `(0,0)`. Position the drawing with `group`, as above. Bounds-based `html.fig` measures the projected shapes automatically.

`polygon3D` draws a closed polygon. It accepts a list of vertex tuples or three equally sized coordinate lists through `f.polygon3D(style,(xs,ys,zs),projection)`. Like the reference implementation, `circle3D` projects the center and retains the radius as a figure-coordinate length. Its arc overload accepts a start/end angle pair in degrees and always draws counterclockwise. The 2D `figure.arc` method uses radians. Coordinates, projection settings, and projected results must be finite.

`circle3Dxy`, `circle3Dyz`, and `circle3Dzx` project points on circles in the XY, YZ, and ZX planes respectively. Call `f.circle3Dxy(style,center,radius,segments,projection,?id)`; the other two planes use the same arguments. `segments` must be at least 3; increasing it produces a smoother approximation. The radius must be finite and nonnegative. Sampling follows `gensvg`, starting at angle `2π/segments`: XY uses `(cx+r*cos θ,cy+r*sin θ,cz)`, YZ uses `(cx,cy+r*cos θ,cz+r*sin θ)`, and ZX uses `(cx+r*cos θ,cy,cz+r*sin θ)`. Output is a closed SVG polygon with `segments` vertices, appearing elliptical or as a line depending on the projection. Bounds include the projected vertices, and group translations are supported.

Curried forms are also available: `f.line3D style projection startPoint endPoint`, `f.polygon3D style projection vertices`, `f.circle3D style projection center radius`, and `f.circle3Dxy style projection center radius segments` (likewise for `yz` and `zx`). Tuple-form methods accept an optional `id`.

### External assets and safe input handling

Generated HTML does not reference external CDNs by default. To use MathJax or a font stylesheet, specify a relative URL to a deployed file or an explicitly chosen HTTPS URL. Aqualis does not bundle or download these external assets.

```fsharp
Compile [HTML] outputdir projectname version <| fun ctx ->
    ctx.HtmlAssets.UseMathJax(Url.relative "assets/mathjax/tex-chtml.js")
    ctx.HtmlAssets.UseFontStylesheet(Url.relative "assets/fonts.css")
    // Add the HTML body here.
```

The PHP APIs also cover session management, CSRF tokens, typed requests/responses, and JSON schema validation. For file uploads, follow the [private storage deployment requirements](php-upload-storage-jp.md).
