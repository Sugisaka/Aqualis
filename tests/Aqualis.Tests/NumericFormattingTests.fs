namespace Aqualis.Tests

open System
open System.Globalization
open System.IO
open System.Text.RegularExpressions
open Xunit
open Aqualis

module NumericFormattingTests =
    [<Fact>]
    let ``Fortran powers preserve negative constant bases`` () =
        use context = Aqualis.BlankWriter Fortran
        let exponent = Var(It 4,"exponent",NaN)
        Assert.Equal("(-2.0d0)**exponent", (Pow(Dt,Dbl -2.0,exponent)).evalF context)
        Assert.Equal("(-2)**exponent", (Pow(It 4,Int -2,exponent)).evalF context)
        Assert.Equal("2.0d0**exponent", (Pow(Dt,Dbl 2.0,exponent)).evalF context)

    [<Fact>]
    let ``wide integer remainder does not narrow its operands to 32 bits`` () =
        let value = Mod(It 8,Var(It 8,"left",NaN),Var(It 8,"right",NaN))
        Assert.Equal(It 8,value.simp.etype)
        use c = Aqualis.BlankWriter C99
        use fortran = Aqualis.BlankWriter Fortran
        Assert.Equal("(left)%(right)",value.evalC c)
        Assert.Equal("mod(left,right)",value.evalF fortran)

    [<Fact>]
    let ``integer argument real functions retain real expression types`` () =
        let x = int0(Var(It 4,"value",NaN))
        let operations: (int0 -> double0) list = [asm.exp; asm.sin; asm.cos; asm.tan; asm.asin; asm.acos; asm.atan; asm.log; asm.log10; asm.sqrt]
        for operation in operations do
            let result:double0 = operation x
            Assert.Equal(Dt,result.Expr.etype)
            Assert.Equal(Dt,result.Expr.simp.etype)

    [<Fact>]
    let ``C integer power remains integer in composed expressions`` () =
        use context = Aqualis.BlankWriter C99
        let x = int0(Var(It 4,"value",NaN),context)
        let power = int0.powr(x,I 3)
        Assert.Equal("aqualis_int_power(value,3)",power.Expr.evalC context)
        Assert.Equal("aqualis_int_mod(aqualis_int_power(value,3),3)",(power % I 3).Expr.evalC context)

    [<Fact>]
    let ``constant integer powers truncate negative exponents and retain boundaries`` () =
        for baseValue,exponent,expected in [(2,-3,0); (-1,-3,-1); (-2,31,System.Int32.MinValue); (2,30,1073741824)] do
            let actual = (int0.powr(I baseValue,I exponent)).Expr.simp
            Assert.True(expr.equal(actual,Int expected))

    [<Fact>]
    let ``invalid constant integer powers produce structured errors`` () =
        for baseValue,exponent,code in [(2,31,"AQL4003"); (0,-1,"AQL4002"); (0,0,"AQL4002")] do
            let result,diagnostics = Diagnostics.Capture(fun () -> (int0.powr(I baseValue,I exponent)).Expr.simp)
            match result with
            |NaN -> ()
            |other -> Assert.Fail($"Expected invalid integer power, got {other}.")
            let diagnostic = Assert.Single diagnostics
            Assert.Equal(code,diagnostic.Code)
            Assert.Equal(Error,diagnostic.Severity)

    let private withCulture (cultureName:string) code =
        let previousCulture = CultureInfo.CurrentCulture
        let previousUiCulture = CultureInfo.CurrentUICulture
        try
            CultureInfo.CurrentCulture <- CultureInfo cultureName
            CultureInfo.CurrentUICulture <- CultureInfo cultureName
            code()
        finally
            CultureInfo.CurrentCulture <- previousCulture
            CultureInfo.CurrentUICulture <- previousUiCulture

    [<Fact>]
    let ``display math builds inline MathJax from typed expressions in a PHP context`` () =
        use context = Aqualis.BlankWriter PHP
        let f = context.html.d0 "f(t)"
        let alpha = context.html.d0 @"\alpha"
        let t = context.html.d0 "t"

        let rendered = context.html.eq (f === asm.sin (alpha * t))

        Assert.Equal(@"\(f(t) = \sin\left(\alpha t\right)\)", rendered)

    [<Fact>]
    let ``writein accepts text combined with typed display math`` () =
        use output = new TemporaryDirectory()

        Compile [PHP] output.Path "expression-text" "1.0" <| fun context ->
            let f = context.html.d0 "f(t)"
            let alpha = context.html.d0 @"\alpha"
            let t = context.html.d0 "t"

            context.writein(
                "正弦波信号を"
                ++ (f === asm.sin(alpha*t))
                ++ "とする。")

        let generated = File.ReadAllText(Path.Combine(output.Path, "expression-text.php"))

        Assert.Contains(
            @"正弦波信号を\(f(t) = \sin\left(\alpha t\right)\)とする。",
            generated)

    [<Fact>]
    let ``integer power promotes its base before evaluating in every backend`` () =
        let result:double0 = asm.pow(int0(Var(It 4,"base",NaN)), int0(Var(It 4,"exponent",NaN)))
        let negativeResult:double0 = asm.pow(int0(Var(It 4,"base",NaN)), -3)
        use cTarget = Aqualis.BlankWriter C99
        use fortranTarget = Aqualis.BlankWriter Fortran
        use pythonTarget = Aqualis.BlankWriter Python

        Assert.Equal(Dt,result.etype)
        Assert.Equal("pow((double)base,exponent)",result.Expr.evalC cTarget)
        Assert.Equal("dble(base)**exponent",result.Expr.evalF fortranTarget)
        Assert.Equal("numpy.power(float(float(base)),exponent)",result.Expr.evalPy pythonTarget)
        Assert.Equal("pow((double)base,-3)",negativeResult.Expr.evalC cTarget)
        Assert.Equal("dble(base)**(-3)",negativeResult.Expr.evalF fortranTarget)
        Assert.Equal("numpy.power(float(float(base)),-3)",negativeResult.Expr.evalPy pythonTarget)

    [<Theory>]
    [<InlineData("ja-JP")>]
    [<InlineData("fr-FR")>]
    [<InlineData("de-DE")>]
    [<InlineData("ar-EG")>]
    let ``finite numeric literals are culture independent`` cultureName =
        withCulture cultureName <| fun () ->
            Assert.Equal("1.5E0", numericFormatController(C99).DtoS 1.5)
            Assert.Equal("1.5d0", numericFormatController(Fortran).DtoS 1.5)
            Assert.Equal("1.5E0", numericFormatController(Python).DtoS 1.5)
            Assert.Equal("1.5", InvariantFormat.number 1.5)

    [<Theory>]
    [<InlineData("de-DE")>]
    [<InlineData("fr-FR")>]
    let ``HTML and LaTeX unit values use invariant decimals`` cultureName =
        withCulture cultureName <| fun () ->
            use htmlContext = Aqualis.BlankWriter HTML
            use htmlWriter =
                new TeXWriter(
                    htmlContext,
                    ReadLabel [],
                    ReadLabel [],
                    ReadLabel [],
                    ReadLabel [],
                    HTML,
                    "")
            use latexContext = Aqualis.BlankWriter LaTeX
            use latexWriter =
                new TeXWriter(
                    latexContext,
                    ReadLabel [],
                    ReadLabel [],
                    ReadLabel [],
                    ReadLabel [],
                    LaTeX,
                    "")

            Assert.Equal("1.5 m", htmlWriter.numunit 1.5 "m")
            Assert.Equal("1.5 [m]", htmlWriter.numunitbr 1.5 "m")
            Assert.Equal("\\SI{1.5}{m}", latexWriter.numunit 1.5 "m")

    [<Fact>]
    let ``Python boolean literals use native capitalization`` () =
        use target = Aqualis.BlankWriter Python

        Assert.Equal("True", True.evalPy target)
        Assert.Equal("False", False.evalPy target)

    [<Fact>]
    let ``complex expression strings preserve real and imaginary parts`` () =
        let value = Cpx(1.25, -2.5)
        let expression = Add(Zt, Cpx(1.0, 2.0), Cpx(3.0, 4.0))

        Assert.Equal("Cpx(1.25, -2.5) ", value.ToString())
        Assert.Contains("Cpx(1, 2)", expression.ToString())
        Assert.Contains("Cpx(3, 4)", expression.ToString())
        Assert.DoesNotContain("Cpx(1.25, 1.25)", value.ToString())

    [<Fact>]
    let ``integer divided by a complex literal simplifies to the quotient`` () =
        let simplified = (Int 2 / Cpx(1.0, 1.0)).simp

        match simplified with
        |Cpx(real, imaginary) ->
            Assert.Equal(1.0, real, 12)
            Assert.Equal(-1.0, imaginary, 12)
        |other ->
            Assert.Fail($"Expected a complex literal, but got {other}.")

    [<Fact>]
    let ``Python integer division and modulo truncate toward zero`` () =
        use target = Aqualis.BlankWriter Python
        use javascriptTarget = Aqualis.BlankWriter JavaScript
        use cTarget = Aqualis.BlankWriter C99
        use fortranTarget = Aqualis.BlankWriter Fortran
        let dividend = Var(It 4, "dividend", NaN)
        let divisor = Var(It 4, "divisor", NaN)
        let left = Add(It 4, Var(It 4, "left", NaN), Var(It 4, "right", NaN))
        let right = Sub(It 4, Var(It 4, "modulus", NaN), Var(It 4, "offset", NaN))

        let division = Div(It 4, dividend, divisor)
        let modulo = Mod(It 4, dividend, divisor)
        let simple = Mod(It 4, Var(It 4, "value", NaN), Int 2).evalPy target
        let compound = Mod(It 4, left, right).evalPy target

        let pythonDivision = division.evalPy target
        let pythonModulo = modulo.evalPy target
        Assert.Equal("_aqualis_int_div(dividend,divisor)", pythonDivision)
        Assert.Contains("_aqualis_dividend - ", pythonModulo)
        Assert.Contains(" * _aqualis_divisor", pythonModulo)
        Assert.Contains("(value, 2)", simple)
        Assert.Contains("(left+right, modulus-offset)", compound)

        Assert.Equal("aqualis_int_div(dividend,divisor)", division.evalC cTarget)
        Assert.Equal("aqualis_int_div(dividend,divisor)", division.evalF fortranTarget)
        Assert.Contains("return Math.trunc(a/b);", division.evalJ javascriptTarget)
        Assert.Equal(
            "Number(dividend)/Number(divisor)",
            Div(Dt, dividend, divisor).evalJ javascriptTarget)
        Assert.Equal("aqualis_int_mod(dividend,divisor)", modulo.evalC cTarget)
        Assert.Equal("aqualis_int_mod(dividend,divisor)", modulo.evalF fortranTarget)

    [<Fact>]
    let ``generated arithmetic preserves multiplication division and remainder grouping`` () =
        let a = Var(It 4, "a", NaN)
        let b = Var(It 4, "b", NaN)
        let c = Var(It 4, "c", NaN)
        let real = Var(Dt, "real", NaN)

        for language,render in
            [ C99, fun (value:expr) (target:Aqualis) -> value.evalC target
              JavaScript, fun value target -> value.evalJ target
              PHP, fun value target -> value.evalPh target ] do
            use target = Aqualis.BlankWriter language
            let modulo left right = if language=C99 then "aqualis_int_mod("+left+","+right+")" else left+"%"+right
            let inner = modulo "b" "c"
            Assert.Equal("a*("+inner+")", render (Mul(It 4, a, Mod(It 4, b, c))) target)
            Assert.Equal(modulo (if language=C99 then "a+b" else "(a+b)") "c", render (Mod(It 4, Add(It 4, a, b), c)) target)
            Assert.Equal(modulo "a" (if language=C99 then "b+c" else "(b+c)"), render (Mod(It 4, a, Add(It 4, b, c))) target)
            Assert.Equal(modulo "a" (if language=C99 then "b*c" else "(b*c)"), render (Mod(It 4, a, Mul(It 4, b, c))) target)
            Assert.Equal(modulo "a" (if language=C99 then inner else "("+inner+")"), render (Mod(It 4, a, Mod(It 4, b, c))) target)
            Assert.Equal("real/("+inner+")", render (Div(Dt, real, Mod(It 4, b, c))) target)

        for language,render in
            [ C99, fun (value:expr) (target:Aqualis) -> value.evalC target
              Fortran, fun value target -> value.evalF target ] do
            use target = Aqualis.BlankWriter language
            Assert.Equal("a*(aqualis_int_div(b,c))", render (Mul(It 4, a, Div(It 4, b, c))) target)

    [<Fact>]
    let ``complex base ten logarithm and casts produce valid target expressions`` () =
        let complexValue = Var(Zt, "z", NaN)
        let remainder = Mod(It 4, Var(It 4, "a", NaN), Var(It 4, "b", NaN))
        use cTarget = Aqualis.BlankWriter C99
        use fortranTarget = Aqualis.BlankWriter Fortran
        use phpTarget = Aqualis.BlankWriter PHP

        Assert.Equal("(clog(z)/log(10.0))", Log10(Zt, complexValue).evalC cTarget)
        Assert.Equal("(log(z)/log(10.0d0))", Log10(Zt, complexValue).evalF fortranTarget)
        Assert.Equal("(double)(aqualis_int_mod(a,b))", ToDbl(remainder).evalC cTarget)
        Assert.Equal("(float)(a%b)", ToDbl(remainder).evalPh phpTarget)

    [<Fact>]
    let ``normal random generation uses unit-variance Box-Muller scaling`` () =
        for language, extension, randomCall in
            [
                C99, ".c", "rand()/RAND_MAX"
                Fortran, ".f90", "call random_number("
                Python, ".py", "random_seed.uniform(0.0, 1.0)"
                JavaScript, ".js", "Math.random()"
                PHP, ".php", "random_int(0, PHP_INT_MAX)"
            ] do
            use output = new TemporaryDirectory()
            let project = "normal-random-scaling"

            Compile [language] output.Path project "1.0" <| fun context ->
                context.ch.d <| fun sample ->
                    context.asm.random_normaldistribution <| fun (_, getNormal) ->
                        getNormal (D 3.0, D 2.0, sample)

            let generated = File.ReadAllText(Path.Combine(output.Path, project + extension))

            Assert.Contains("sqrt(-2", generated)
            Assert.DoesNotContain("sqrt(-log", generated)
            Assert.Equal(3, Regex.Matches(generated, Regex.Escape(randomCall)).Count)
            if language = PHP then
                for line in generated.Split('\n') do
                    if line.Contains(randomCall) then
                        Assert.StartsWith("<?php ", line.Trim())
                        Assert.EndsWith(" ?>", line.Trim())
            let loopIndex = generated.IndexOf("while(", StringComparison.Ordinal)
            let logarithmIndex = generated.IndexOf("log(", StringComparison.Ordinal)
            Assert.True(loopIndex >= 0)
            Assert.True(logarithmIndex > loopIndex)
            Assert.Matches(Regex(@"while\([^\r\n]+\s<=\s[^\r\n]+\)"), generated)

    [<Fact>]
    let ``JavaScript and PHP reject unsupported explicit random seeds`` () =
        for language in [JavaScript; PHP] do
            use output = new TemporaryDirectory()
            Assert.Throws<InvalidOperationException>(fun () ->
                Compile [language] output.Path "unsupported-random-seed" "1" <| fun context ->
                    context.asm.random <| fun (setSeed, _) ->
                        setSeed (fun seed -> seed[0] <== 42))
            |> ignore

    [<Fact>]
    let ``Python while loop includes the required colon`` () =
        use output = new TemporaryDirectory()
        let project = "normal-random-python-loop"

        Compile [Python] output.Path project "1.0" <| fun context ->
            context.ch.d <| fun sample ->
                context.asm.random_normaldistribution <| fun (_, getNormal) ->
                    getNormal (D 1.0, D 0.0, sample)

        let generated = File.ReadAllText(Path.Combine(output.Path, project + ".py"))
        Assert.Matches(Regex(@"while\([^\r\n]+\):"), generated)

    [<Fact>]
    let ``Python temporary arrays are declared with their numeric dtype`` () =
        use output = new TemporaryDirectory()
        let project = "python-temporary-array-dtypes"

        Compile [Python] output.Path project "1.0" <| fun context ->
            context.ch.i01 ignore
            context.ch.d01 ignore
            context.ch.z01 ignore
            context.ch.i02 ignore
            context.ch.d02 ignore
            context.ch.z02 ignore
            context.ch.i03 ignore
            context.ch.d03 ignore
            context.ch.z03 ignore

        let generated = File.ReadAllText(Path.Combine(output.Path, project + ".py"))

        Assert.Contains("i1001 = numpy.array([], dtype=int)", generated)
        Assert.Contains("d1001 = numpy.array([], dtype=float)", generated)
        Assert.Contains("z1001 = numpy.array([], dtype=numpy.complex128)", generated)
        Assert.Contains("i2001 = numpy.array([[]], dtype=int)", generated)
        Assert.Contains("d2001 = numpy.array([[]], dtype=float)", generated)
        Assert.Contains("z2001 = numpy.array([[]], dtype=numpy.complex128)", generated)
        Assert.Contains("i3001 = numpy.array([[[]]], dtype=int)", generated)
        Assert.Contains("d3001 = numpy.array([[[]]], dtype=float)", generated)
        Assert.Contains("z3001 = numpy.array([[[]]], dtype=numpy.complex128)", generated)

    [<Fact>]
    let ``Python FFT uses NumPy without a pyFFTW dependency`` () =
        use output = new TemporaryDirectory()

        Compile [Python] output.Path "python-fft-numpy" "1.0" <| fun context ->
            context.ch.z1 4 <| fun input ->
                context.ch.z1 4 <| fun transformed ->
                    context.fft1.fft("plan", input, transformed)

        let generated =
            File.ReadAllText(Path.Combine(output.Path, "python-fft-numpy.py"))

        Assert.Contains("numpy.fft.fftshift(", generated)
        Assert.Contains("numpy.fft.fft(", generated)
        Assert.DoesNotContain("pyfftw", generated)

    [<Fact>]
    let ``Python inverse FFT cancels NumPy inverse normalization`` () =
        use output = new TemporaryDirectory()

        Compile [Python] output.Path "python-fft-scaling" "1.0" <| fun context ->
            context.ch.z1 4 <| fun input ->
                context.ch.z1 4 <| fun transformed ->
                    context.fft1.fft("forwardPlan1", input, transformed)
                    context.fft1.ifft("inversePlan1", transformed, input)
            context.ch.z2 (2, 3) <| fun input ->
                context.ch.z2 (2, 3) <| fun transformed ->
                    context.fft2.fft("forwardPlan2", input, transformed)
                    context.fft2.ifft("inversePlan2", transformed, input)

        let generated =
            File.ReadAllText(Path.Combine(output.Path, "python-fft-scaling.py"))

        Assert.Contains("numpy.fft.ifft(", generated)
        Assert.Contains("numpy.fft.ifft2(", generated)
        Assert.Contains("numpy.fft.ifftshift(", generated)
        Assert.DoesNotContain("pyfftw", generated)
        Assert.Equal(
            2,
            System.Text.RegularExpressions.Regex.Matches(generated, "#normalize").Count)

    [<Fact>]
    let ``complex literals render without recursively simplifying their expansion`` () =
        use output = new TemporaryDirectory()
        let value = Cpx(1.0, 2.0)
        let cases : (Language * (expr -> Aqualis -> string)) list =
            [
                C99, fun expression target -> expression.evalC target
                Fortran, fun expression target -> expression.evalF target
                Python, fun expression target -> expression.evalPy target
            ]

        for language, render in cases do
            let target =
                new Aqualis(
                    Some output.Path,
                    Some ("complex-" + language.ToString()),
                    language)

            try
                let format = numericFormatController language
                let expected =
                    match language with
                    |Fortran ->
                        "(" + format.DtoS 1.0 + "," + format.DtoS 2.0 + ")"
                    |Python ->
                        "(" + format.DtoS 1.0 + "+1j*" + format.DtoS 2.0 + ")"
                    |_ ->
                        "(" + format.DtoS 1.0 + "+uj*" + format.DtoS 2.0 + ")"

                Assert.Equal(expected, render value target)
            finally
                target.close()
                target.delete()

    [<Fact>]
    let ``Fortran imaginary unit uses a complex literal without declaring uj`` () =
        use output = new TemporaryDirectory()
        let project = "fortran-imaginary-unit"

        Compile [Fortran] output.Path project "1.0" <| fun context ->
            context.ch.z <| fun value ->
                value <== context.asm.uj

        let generated =
            File.ReadAllText(Path.Combine(output.Path, project + ".f90"))

        Assert.Contains("(0d0,1d0)", generated)
        Assert.DoesNotContain(":: uj", generated)
        Assert.DoesNotMatch(Regex(@"\buj\b"), generated)

    [<Fact>]
    let ``JavaScript conversions use valid JavaScript syntax`` () =
        use output = new TemporaryDirectory()
        use target =
            new Aqualis(Some output.Path, Some "javascript-conversions", JavaScript)

        let floatingValue = Var(Dt, "value", NaN)
        let integerValue = Var(It 4, "count", NaN)

        Assert.Equal(
            "Math.trunc(value)",
            ToInt floatingValue |> fun expression -> expression.evalJ target)
        Assert.Equal(
            "Number(count)",
            ToDbl integerValue |> fun expression -> expression.evalJ target)

    [<Fact>]
    let ``JavaScript rejects unsupported expressions`` () =
        use output = new TemporaryDirectory()
        use target =
            new Aqualis(Some output.Path, Some "javascript-unsupported", JavaScript)

        let complexValue = Var(Zt, "complexValue", NaN)
        let otherComplexValue = Var(Zt, "otherComplexValue", NaN)
        let unsupported =
            [
                "complex-number literals", Cpx(1.0, 2.0)
                "complex-number values", complexValue
                "complex-number arithmetic",
                    Add(Zt, complexValue, otherComplexValue)
                "complex-number functions", Exp(Zt, complexValue)
                "the absolute-value operation for complex numbers",
                    Abs(Dt, complexValue)
                "complex-number comparisons",
                    Eq(complexValue, otherComplexValue)
                "the real-part operation (Re)", Re complexValue
                "the imaginary-part operation (Im)", Im complexValue
                "the complex-conjugate operation (Conj)", Conj complexValue
                "complex-number array values",
                    Idx1(Zt, "complexValues", Int 0)
                "two-dimensional array indexing",
                    Idx2(Dt, "matrix", Int 0, Int 1)
                "three-dimensional array indexing",
                    Idx3(Dt, "tensor", Int 0, Int 1, Int 2)
            ]

        for operation,expression in unsupported do
            let error =
                Assert.Throws<NotSupportedException>(fun () ->
                    expression.evalJ target |> ignore)

            Assert.Equal(
                $"JavaScript code generation does not support {operation}.",
                error.Message)

        let unsupportedDisplayOperations : (string * (unit -> unit)) list =
            [ "equation display", fun () ->
                  expr.equivJ (Int 1) (Int 2) target
              "aligned equation display", fun () ->
                  expr.equivAlignJ (Int 1) (Int 2) target ]

        for operation,render in unsupportedDisplayOperations do
            let error =
                Assert.Throws<NotSupportedException>(Action render)
            Assert.Equal(
                $"JavaScript code generation does not support {operation}.",
                error.Message)

    [<Fact>]
    let ``JavaScript public multidimensional arrays use flat indexing`` () =
        use output = new TemporaryDirectory()

        Compile [JavaScript] output.Path "javascript-arrays" "1.0" <| fun context ->
            let matrix = context.var.d2("matrix", 2, 3)
            let tensor = context.var.i3("tensor", 2, 3, 4)
            let matrixElement = matrix[1,2]
            let tensorElement = tensor[1,2,3]

            match matrixElement.Expr with
            |Idx1(_,name,index) ->
                Assert.Equal("matrix", name)
                Assert.Contains("matrix_size[0]", index.evalJ context)
            |expression -> failwithf "Expected flat matrix indexing, but got %A." expression

            match tensorElement.Expr with
            |Idx1(_,name,index) ->
                Assert.Equal("tensor", name)
                Assert.Contains("tensor_size[0]", index.evalJ context)
                Assert.Contains("tensor_size[1]", index.evalJ context)
            |expression -> failwithf "Expected flat tensor indexing, but got %A." expression

            matrixElement <== 5.0
            tensorElement <== 7
            matrix <== 1.5
            tensor <== 2

        let generated = File.ReadAllText(Path.Combine(output.Path, "javascript-arrays.js"))
        Assert.Contains("let matrix = Array(6);", generated)
        Assert.Contains("let matrix_size = [2, 3];", generated)
        Assert.Contains("let tensor = Array(24);", generated)
        Assert.Contains("let tensor_size = [2, 3, 4];", generated)
        Assert.Contains("matrix_size[0]", generated)
        Assert.Contains("tensor_size[0]", generated)
        Assert.Contains("tensor_size[1]", generated)

    [<Fact>]
    let ``JavaScript dynamic multidimensional arrays initialize and reset every dimension`` () =
        use output = new TemporaryDirectory()

        Compile [JavaScript] output.Path "javascript-dynamic-arrays" "1.0" <| fun context ->
            let matrix = context.var.i2 "matrix"
            let tensor = context.var.d3 "tensor"
            matrix.allocate(2,3)
            tensor.allocate(2,3,4)
            matrix[1,2] <== 5
            tensor[1,2,3] <== 7.0
            matrix.deallocate()
            tensor.deallocate()

        let generated = File.ReadAllText(Path.Combine(output.Path, "javascript-dynamic-arrays.js"))
        Assert.Contains("let matrix = Array();", generated)
        Assert.Contains("let matrix_size = [-1, -1];", generated)
        Assert.Contains("let tensor = Array();", generated)
        Assert.Contains("let tensor_size = [-1, -1, -1];", generated)
        Assert.Contains("matrix_size[0] = 2;", generated)
        Assert.Contains("matrix_size[1] = 3;", generated)
        Assert.Contains("tensor_size[0] = 2;", generated)
        Assert.Contains("tensor_size[1] = 3;", generated)
        Assert.Contains("tensor_size[2] = 4;", generated)
        Assert.Contains("matrix_size[0] = -1;", generated)
        Assert.Contains("matrix_size[1] = -1;", generated)
        Assert.Contains("tensor_size[0] = -1;", generated)
        Assert.Contains("tensor_size[1] = -1;", generated)
        Assert.Contains("tensor_size[2] = -1;", generated)

    [<Fact>]
    let ``JavaScript loop exits use break instead of goto`` () =
        use output = new TemporaryDirectory()
        let path = Path.Combine(output.Path, "javascript-loop.js")

        Aqualis.makeProgramWithContext
            (output.Path, "javascript-loop.js", JavaScript)
            (fun context ->
                expr.loopJ context <| fun (exit,_) -> exit()
                expr.range_exitJ context None (Int 0) (Int 2) <| fun (exit,_) ->
                    exit()
                context.close())

        let generated = File.ReadAllText path
        Assert.Matches(@"break _aqualis_loop_[0-9]+;", generated)
        Assert.DoesNotContain("goto", generated)

    [<Fact>]
    let ``non-finite numeric literals have explicit language representations`` () =
        Assert.Equal("NAN", numericFormatController(C99).DtoS Double.NaN)
        Assert.Equal("INFINITY", numericFormatController(C99).DtoS Double.PositiveInfinity)
        Assert.Equal("-INFINITY", numericFormatController(C99).DtoS Double.NegativeInfinity)

        Assert.Equal("float('nan')", numericFormatController(Python).DtoS Double.NaN)
        Assert.Equal("float('inf')", numericFormatController(Python).DtoS Double.PositiveInfinity)
        Assert.Equal("-float('inf')", numericFormatController(Python).DtoS Double.NegativeInfinity)

        Assert.Equal(
            "ieee_value(0.0d0, ieee_quiet_nan)",
            numericFormatController(Fortran).DtoS Double.NaN)
        Assert.Equal(
            "ieee_value(0.0d0, ieee_positive_inf)",
            numericFormatController(Fortran).DtoS Double.PositiveInfinity)
        Assert.Equal(
            "ieee_value(0.0d0, ieee_negative_inf)",
            numericFormatController(Fortran).DtoS Double.NegativeInfinity)

    [<Fact>]
    let ``machine-readable artifact formatting rejects non-finite values`` () =
        Assert.Throws<ArgumentException>(fun () -> InvariantFormat.number Double.NaN |> ignore)
        |> ignore
        Assert.Throws<ArgumentException>(fun () -> InvariantFormat.number Double.PositiveInfinity |> ignore)
        |> ignore
        Assert.Throws<ArgumentException>(fun () -> InvariantFormat.number Double.NegativeInfinity |> ignore)
        |> ignore

    [<Fact>]
    let ``generated source keeps decimal points under a comma-decimal culture`` () =
        use output = new TemporaryDirectory()

        withCulture "fr-FR" <| fun () ->
            Compile
                [Fortran; C99; Python]
                output.Path
                "culture"
                "1.0"
                (fun environment ->
                    let value = environment.var.d0 "value"
                    value <== 1.5)

        let fortran = File.ReadAllText(Path.Combine(output.Path, "culture.f90"))
        let c = File.ReadAllText(Path.Combine(output.Path, "culture.c"))
        let python = File.ReadAllText(Path.Combine(output.Path, "culture.py"))

        Assert.Contains("value = 1.5d0", fortran)
        Assert.Contains("value = 1.5E0", c)
        Assert.Contains("value = 1.5E0", python)
        Assert.DoesNotContain("1,5", fortran)
        Assert.DoesNotContain("1,5", c)
        Assert.DoesNotContain("1,5", python)

    [<Fact>]
    let ``Fortran output imports IEEE arithmetic when using explicit non-finite values`` () =
        use output = new TemporaryDirectory()

        Compile
            [Fortran]
            output.Path
            "nonfinite"
            "1.0"
            (fun environment ->
                let value = environment.var.d0 "value"
                value <== Double.NaN)

        let generated =
            File.ReadAllText(Path.Combine(output.Path, "nonfinite.f90"))

        Assert.Contains("use, intrinsic :: ieee_arithmetic", generated)
        Assert.Contains("ieee_value(0.0d0, ieee_quiet_nan)", generated)
