namespace Aqualis.GeneratedCodeSmoke

open System
open System.IO
open Aqualis

module Program =
    let private generationTargets =
        [ "c", C99
          "fortran", Fortran
          "python", Python
          "javascript", JavaScript
          "php", PHP ]

    let private generateNegativeRealSqrt outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "real-negative-sqrt-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            context.print.t (asm.sqrt (D -4.0))
            context.print.t (asm.sqrt (-(D 4.0)))

    let private generatePowerAndZeroRegression outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "power-zero-regression-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let value = context.var.d0 "value"
            value <== 3.0
            context.print.t (D 0.0 * value)
            context.print.t (value - value)
            context.print.t (double0.powr(D -4.0, D 0.5))
            context.print.t (complex0.powr(complex0(Dbl -4.0), D 0.5))
            let runtimeBase = context.var.d0 "runtimeBase"
            let runtimeExponent = context.var.d0 "runtimeExponent"
            runtimeBase <== -4.0
            runtimeExponent <== 0.5
            context.print.t (double0.powr(runtimeBase, runtimeExponent))
            context.print.t (complex0.powr(runtimeBase.ToComplex0, runtimeExponent))

    let private generatePythonEmptySuites outputRoot =
        let outputDirectory = Path.Combine(outputRoot,"python-empty-suites")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [Python] outputDirectory "smoke" "1.0" <| fun context ->
            expr.forLoopPy context (Int 0,Int 1) (fun _ -> ())
            expr.whiledoPy context False (fun () -> ())
            expr.rangePy context None (Int 0) (Int 1) (fun _ -> ())
            expr.range_exitPy context None (Int 0) (Int 1) (fun _ -> ())
            expr.branchPy context <| fun (ifCode,elifCode,elseCode) ->
                ifCode True (fun () -> ())
                elifCode False (fun () -> ())
                elseCode (fun () -> ())

    let private generateArithmeticAndComplexRegression outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "arithmetic-complex-regression-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            context.print.t (I 2 + D 0.0)
            context.print.t (I 2 / I 1)
            context.print.t (I 2 / I 2)
            let infinite = context.var.d0 "infinite"
            infinite <== Double.PositiveInfinity
            context.print.t (D 0.0 * infinite)
            context.print.t (infinite - infinite)
            for magnitude in [1.0e-200; 1.0e308] do
                let value = complex0(Cpx(magnitude,magnitude))
                context.print.t (value/value)
            let complexValue = context.var.z0 "complexValue"
            complexValue <== complex0(Cpx(1.0,Double.PositiveInfinity))
            context.print.t complexValue
            complexValue <== complex0(Cpx(Double.NaN,1.0))
            context.print.t complexValue
            let overflowingProduct = context.var.d0 "overflowingProduct"
            overflowingProduct <== 2.0
            context.print.t ((overflowingProduct*D 1.0e308)*D 1.0e-308)
            let roundedSum = context.var.d0 "roundedSum"
            roundedSum <== 1.0
            context.print.t ((roundedSum+D 1.0e308)-D 1.0e308)
            context.print.t (asm.abs (I Int32.MinValue))
            context.print.t (I Int32.MinValue)

    let private generate outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore

        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            // Node.js does not provide the browser-style print function emitted by Aqualis.
            if language = JavaScript then
                context.writein "globalThis.print = console.log;"

            let value = context.var.i0 "value"
            value <== 40
            value <== value + 2

            if language = C99 || language = Fortran || language = Python then
                // Based on test/test5/test5.fsx: exercise text and binary write/read round trips.
                let fileNamePrefix =
                    String.replicate 120 "a" + "-%-'quoted'-"
                let textFileName = fileNamePrefix ++ value ++ ".txt"
                context.io.fileOutput textFileName <| fun writer ->
                    writer.t value
                let textValue = context.var.i0 "textValue"
                textValue <== 0
                context.io.fileInput textFileName <| fun reader ->
                    reader.t textValue

                let binaryFileName = "binary-" ++ value ++ ".bin"
                context.io.binfileOutput binaryFileName <| fun writer ->
                    writer.b value
                let binaryValue = context.var.i0 "binaryValue"
                binaryValue <== 0
                context.io.binfileInput binaryFileName <| fun reader ->
                    reader.b binaryValue

                // Based on test/test0/test0.fsx: exercise all dynamic-array ranks.
                let vector = context.var.i1 "vector"
                let matrix = context.var.i2 "matrix"
                let tensor = context.var.i3 "tensor"
                vector.allocate 2
                matrix.allocate(2, 3)
                tensor.allocate(2, 3, 4)
                vector[1] <== textValue
                matrix[1, 2] <== binaryValue
                tensor[1, 2, 3] <== -42
                let result = context.var.i0 "result"
                result <== vector[1] + matrix[1, 2] + tensor[1, 2, 3]
                vector.deallocate()
                matrix.deallocate()
                tensor.deallocate()
                context.print.t result
            else
                context.print.t value

    let private generateJavaScriptIntegerDivision outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "javascript-integer-division")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [JavaScript] outputDirectory "smoke" "1.0" <| fun context ->
            context.writein "globalThis.print = console.log;"
            let left = context.var.i0 "left"
            let right = context.var.i0 "right"
            let negative = context.var.i0 "negative"
            left <== 5
            right <== 2
            negative <== -5
            let dividend = Var(It 4, "left", NaN)
            let divisor = Var(It 4, "right", NaN)
            context.print.t (int0(Div(It 4, dividend, divisor)))
            context.print.t (int0(Div(It 4, Var(It 4, "negative", NaN), divisor)))
            context.print.t (double0(Div(Dt, dividend, divisor)))

    let private generateArithmeticPrecedence outputRoot (directoryName,language) =
        let outputDirectory = Path.Combine(outputRoot, "precedence-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            if language = JavaScript then
                context.writein "globalThis.print = console.log;"
            let a = context.var.i0 "a"
            let b = context.var.i0 "b"
            let c = context.var.i0 "c"
            let ten = context.var.i0 "ten"
            let real = context.var.d0 "real"
            a <== 5
            b <== 3
            c <== 2
            ten <== 10
            real <== 8.0
            let printResult (value:int0) =
                context.print.t value
                if language = PHP then context.writein "<?php echo ' '; ?>"
            printResult (int0(Mul(It 4, a.Expr, Div(It 4, b.Expr, c.Expr))))
            printResult (int0(Mul(It 4, a.Expr, Mod(It 4, b.Expr, c.Expr))))
            printResult (int0(Mod(It 4, ten.Expr, Add(It 4, b.Expr, c.Expr))))
            printResult (int0(Mod(It 4, Add(It 4, b.Expr, c.Expr), Int 4)))
            printResult (int0(ToInt(Div(Dt, real.Expr, Mod(It 4, a.Expr, b.Expr)))))
            printResult (int0(Mod(It 4, ten.Expr, Mod(It 4, a.Expr, b.Expr))))
            printResult (int0(Mod(It 4, a.Expr, Mul(It 4, b.Expr, c.Expr))))

    let private generateComplexMathRegression outputRoot (directoryName,language) =
        let outputDirectory = Path.Combine(outputRoot, "complex-math-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let literal = complex0(Cpx(3.0, 4.0))
            let value = context.var.z0 "value"
            value <== literal
            let logarithm = asm.log literal
            let baseTenLogarithm = asm.log10 value
            context.print.t (asm.abs literal)
            context.print.t logarithm.re
            context.print.t logarithm.im
            context.print.t baseTenLogarithm.re
            context.print.t baseTenLogarithm.im

            let negative = complex0(Cpx(-4.0, 0.0))
            let outside = complex0(Cpx(2.0, 0.0))
            let large = complex0(Cpx(1.0e308, 1.0e308))
            for result in
                [ asm.log negative
                  asm.log10 negative
                  asm.asin outside
                  asm.acos outside
                  asm.sqrt large ] do
                context.print.t result.re
                context.print.t result.im

            let negativeReal = context.var.d0 "negativeReal"
            let outsideReal = context.var.d0 "outsideReal"
            negativeReal <== -4.0
            outsideReal <== 2.0
            for result in
                [ asm.log negativeReal.ToComplex0
                  asm.log10 negativeReal.ToComplex0
                  asm.asin outsideReal.ToComplex0
                  asm.acos outsideReal.ToComplex0
                  asm.sqrt negativeReal.ToComplex0 ] do
                context.print.t result.re
                context.print.t result.im

            let largeImaginary = complex0(Cpx(1.0,710.0))
            let largeExponential = asm.exp (complex0(Cpx(710.0,System.Math.PI/4.0)))
            context.print.t largeExponential.re
            context.print.t largeExponential.im
            let largeInverseArgument = complex0(Cpx(1.0e308,1.0))
            for result in [ asm.asin largeInverseArgument; asm.acos largeInverseArgument ] do
                context.print.t result.re
                context.print.t result.im
            let smallArctangent = asm.atan (complex0(Cpx(1.0e-20,1.0e-20)))
            context.print.t smallArctangent.re
            context.print.t smallArctangent.im
            for result in
                [ asm.sin largeImaginary
                  asm.cos largeImaginary
                  asm.tan largeImaginary
                  asm.tan (complex0(Cpx(1.0,750.0))) ] do
                context.print.t result.re
                context.print.t result.im

            let realTrigonometricInput = context.var.d0 "realTrigonometricInput"
            realTrigonometricInput <== 1.0
            for result in
                [ asm.exp realTrigonometricInput.ToComplex0
                  asm.sin realTrigonometricInput.ToComplex0
                  asm.cos realTrigonometricInput.ToComplex0
                  asm.tan realTrigonometricInput.ToComplex0
                  asm.atan realTrigonometricInput.ToComplex0 ] do
                context.print.t result.re
                context.print.t result.im

            let realAsComplex = context.var.d0 "realAsComplex"
            realAsComplex <== 1.234567890123456
            context.print.t realAsComplex.ToComplex0.re
            context.print.t realAsComplex.ToComplex0.im
            context.print.t (asm.conj realAsComplex.ToComplex0).re
            let integerAsComplex = context.var.i0 "integerAsComplex"
            integerAsComplex <== 7
            context.print.t integerAsComplex.ToComplex0.re

            let factor = complex0(Cpx(1.0,2.0))
            for result in [ value * factor; value / factor ] do
                context.print.t result.re
                context.print.t result.im

            let preciseComplex = context.var.z0 "preciseComplex"
            preciseComplex <== complex0(Cpx(1.234567890123456,2.345678901234567))
            context.print.t preciseComplex.re

            if language = C99 then
                let dividend = context.var.i0 "dividend"
                let divisor = context.var.i0 "divisor"
                dividend <== 5
                divisor <== 3
                context.print.t (asm.todouble(dividend % divisor))

    let private generateIntegerQuotientRegression outputRoot (directoryName,language) =
        let outputDirectory = Path.Combine(outputRoot, "integer-quotient-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            if language = JavaScript then
                context.writein "globalThis.print = console.log;"
            let a = context.var.i0 "a"
            let b = context.var.i0 "b"
            let negative = context.var.i0 "negative"
            a <== 5
            b <== 2
            negative <== -1
            let quotient = a ./ 3
            let separator() =
                if language = PHP then context.writein "<?php echo ' '; ?>"
            context.print.t (quotient + (b ./ 3))
            separator()
            context.print.t (quotient - (negative ./ 3))
            separator()
            context.print.t (quotient * 2)
            separator()
            context.print.t (2 * quotient)
            separator()
            context.print.t (quotient / 2)

    let private generateCArrayCase outputRoot caseName debugMode (code:Aqualis -> unit) =
        let outputDirectory = Path.Combine(outputRoot, "c-array-" + caseName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [C99] outputDirectory "smoke" "1.0" <| fun context ->
            if debugMode then context.Setting.DebugMode ON
            code context

    type private FieldSample(name, context:Aqualis) =
        inherit structureValue("field_sample", name, context)
        member _.Count = context.str.i0("field_sample", name, "count")
        member _.Data = context.str.z2("field_sample", name, "data")

    let private generateCArrayCases outputRoot =
        generateCArrayCase outputRoot "structures" true <| fun context ->
            let descriptor = { StructureName = "field_sample"; Wrap = fun (name,ctx) -> FieldSample(name,ctx) }
            let line = structureArray1<FieldSample>(descriptor,"line",0,context)
            let plane = structureArray2<FieldSample>(descriptor,"plane",0,0,context)
            let cube = structureArray3<FieldSample>(descriptor,"cube",0,0,0,context)
            let result = context.var.i0 "result"
            result <== 0
            let check (sample:FieldSample) =
                // A non-null member would fail the allocation guard on its first use.
                let data = sample.Data
                data.allocate(2,3)
                data[1,2] <== 1
                result <== result + sample.Count + data.size1
                data.deallocate()
            line.allocate 2
            plane.allocate(2,3)
            cube.allocate(2,3,4)
            line.foreach <| fun i -> check line[i]
            plane.foreach <| fun (i,j) -> check plane[i,j]
            cube.foreach <| fun (i,j,k) -> check cube[i,j,k]
            line.deallocate()
            plane.deallocate()
            cube.deallocate()
            context.print.t result

        generateCArrayCase outputRoot "success" true <| fun context ->
            let vector = context.var.i1 "vector"
            let matrix = context.var.i2 "matrix"
            let tensor = context.var.i3 "tensor"
            vector.allocate 2
            matrix.allocate(2, 3)
            tensor.allocate(2, 3, 4)
            vector[1] <== 10
            matrix[1, 2] <== 20
            tensor[1, 2, 3] <== 12
            let result = context.var.i0 "result"
            result <== vector[1] + matrix[1, 2] + tensor[1, 2, 3]
            vector.deallocate()
            matrix.deallocate()
            tensor.deallocate()
            context.print.t result

        generateCArrayCase outputRoot "double-allocate" true <| fun context ->
            let vector = context.var.i1 "vector"
            vector.allocate 2
            vector.allocate 2

        generateCArrayCase outputRoot "unallocated-access" true <| fun context ->
            let vector = context.var.i1 "vector"
            vector[0] <== 1

        generateCArrayCase outputRoot "double-free" true <| fun context ->
            let vector = context.var.i1 "vector"
            vector.allocate 2
            vector.deallocate()
            vector.deallocate()

        generateCArrayCase outputRoot "invalid-size" true <| fun context ->
            let vector = context.var.i1 "vector"
            vector.allocate 0

        generateCArrayCase outputRoot "overflow" true <| fun context ->
            let tensor = context.var.i3 "tensor"
            tensor.allocate(Int32.MaxValue, Int32.MaxValue, Int32.MaxValue)

        generateCArrayCase outputRoot "out-of-bounds" true <| fun context ->
            let matrix = context.var.i2 "matrix"
            matrix.allocate(2, 3)
            matrix[2, 0] <== 1

        generateCArrayCase outputRoot "malloc-failure" true <| fun context ->
            let vector = context.var.i1 "vector"
            vector.allocate 2
        File.WriteAllText(
            Path.Combine(outputRoot, "c-array-malloc-failure", "malloc-fail.c"),
            "#include <stddef.h>\nvoid *__wrap_malloc(size_t size) { (void)size; return NULL; }\n")

        generateCArrayCase outputRoot "release-negative" false <| fun context ->
            let vector = context.var.i1 "vector"
            vector.allocate -1

        generateCArrayCase outputRoot "release-overflow" false <| fun context ->
            let tensor = context.var.i3 "tensor"
            tensor.allocate(Int32.MaxValue, Int32.MaxValue, Int32.MaxValue)

        generateCArrayCase outputRoot "release-malloc-failure" false <| fun context ->
            let vector = context.var.i1 "vector"
            vector.allocate 2
        File.WriteAllText(
            Path.Combine(outputRoot, "c-array-release-malloc-failure", "malloc-fail.c"),
            "#include <stddef.h>\nvoid *__wrap_malloc(size_t size) { (void)size; return NULL; }\n")

    let private generatePhpUpload outputRoot directoryName destinationDirectory additionalPublicDirectories =
        let outputDirectory = Path.Combine(outputRoot, directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        let policy =
            { UploadPolicy.create destinationDirectory 1024L ["text/plain", "txt"] with
                AdditionalPublicDirectories = additionalPublicDirectories }
        Compile [PHP] outputDirectory "upload" "1.0" <| fun context ->
            let upload = postFile.single(context, "file")
            let result = upload.save(policy)
            context.php.phpcode <| fun () ->
                context.writein "header('Content-Type: application/json');"
                context.writein ("echo json_encode(" + result.Results.code + ", JSON_THROW_ON_ERROR);")

    let private generatePhpUploads outputRoot =
        generatePhpUpload outputRoot "php-upload-private" "../private-uploads" []
        generatePhpUpload outputRoot "php-upload-public" "." []
        generatePhpUpload outputRoot "php-upload-alias" "../private-uploads" ["public-link"]

    let private generatePythonSciPy outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "python-scipy")
        Directory.CreateDirectory(outputDirectory) |> ignore

        Compile [Python] outputDirectory "smoke" "1.0" <| fun context ->
            let argument = context.var.d0 "argument"
            argument <== 0.0
            asm.besselj0 argument <| fun result -> context.print.t result

    let private generateCBessel outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "c-bessel")
        Directory.CreateDirectory(outputDirectory) |> ignore

        Compile [C99] outputDirectory "smoke" "1.0" <| fun context ->
            let argument = context.var.d0 "argument"
            argument <== 1.0
            asm.besselj0 argument <| fun result -> context.print.t result
            asm.bessely0 argument <| fun result -> context.print.t result
            asm.besselj1 argument <| fun result -> context.print.t result
            asm.bessely1 argument <| fun result -> context.print.t result
            asm.besselh0 argument <| fun result ->
                context.print.t result.re
                context.print.t result.im
            asm.besselh1 argument <| fun result ->
                context.print.t result.re
                context.print.t result.im

    let private generateDistributedC outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "c-distributed")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [C99] outputDirectory "distributed" "1.0" <| fun context ->
            use scripts = new shellscript.Shell(context, outputDirectory, "distributed", 1)
            scripts.AddProcess()
            context.print.t (int0(Int 42))

    let private generateLeadingHyphenC outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "c-leading-hyphen")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [C99] outputDirectory "-leading" "1.0" <| fun context ->
            context.print.t (int0(Int 42))

    let private generateLeadingHyphenFortran outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "fortran-leading-hyphen")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [Fortran] outputDirectory "-leading" "1.0" <| fun context ->
            context.print.t (int0(Int 42))

    let private generatePhpTextValidation outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "php-text-validation")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [PHP] outputDirectory "validation" "1.0" <| fun context ->
            let value =
                context.request.post.RequiredText(
                    FieldName.create "value",
                    minLength = 2,
                    maxLength = 2,
                    maxUtf8Bytes = 6)
            context.php.phpcode <| fun () ->
                for assignment in
                    [ "$_POST['value'] = 'あい';"
                      "$_POST['value'] = 'abc';"
                      "$_POST['value'] = chr(255);"
                      "$_POST['value'] = 'あいえ';" ] do
                    context.writein assignment
                    context.writein ("echo (" + value.IsValid.code + ") ? '1' : '0';")

    let private generateOutputEscaping outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "output-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            if language = JavaScript then
                context.writein "globalThis.print = console.log;"
            let value = context.var.i0 "value"
            value <== 7
            context.print.s "a\"b\\c%"
            context.print.tt (st "x%=" ++ value)
            context.print.tt (st "only%text")
            if language = C99 || language = Python then
                context.io.fileOutput "literal.txt" <| fun writer ->
                    writer.cc (st "file\"\\%")
                    writer.cc (st "mix%=" ++ value)

    let private generateTextRead outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "read-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let value = context.var.i0 "value"
            let sum = context.var.i0 "sum"
            sum <== 0
            context.io.file_Read (st "data file.txt") (iv value) <| fun _ ->
                sum <== sum + value
            context.print.t sum

    let private generateSplineValidation outputRoot (directoryName, language) caseName =
        let outputDirectory = Path.Combine(outputRoot, "spline-" + directoryName + "-" + caseName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let spline = context.interpolate.splineDouble()
            spline.X.allocate 2
            spline.Y.allocate 2
            spline.X[0] <== 0.0
            spline.X[1] <== (if caseName = "unordered" then 0.0 else 1.0)
            spline.Y[0] <== 0.0
            spline.Y[1] <== (if caseName = "non-finite-y" then Double.NaN else 10.0)
            spline.set()
            let result = context.var.d0 "result"
            let query = context.var.d0 "query"
            query <== (if caseName = "out-of-range" then -1.0 else 0.5)
            if caseName = "literal" then
                spline.p result (double0(Dbl 0.5))
            else
                spline.p result query
            context.print.t result

    let private generateFixedFileIo outputRoot (directoryName, language) =
        let generate caseName code =
            let outputDirectory = Path.Combine(outputRoot, caseName + "-" + directoryName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [language] outputDirectory "smoke" "1.0" code

        generate "text-writer" <| fun context ->
            context.io.fileOutput "result.txt" <| fun writer ->
                writer.t "hello\"\\%"
                writer.tt (st "value=" ++ int0(Int 7))

        generate "text-reader" <| fun context ->
            let value = context.var.i0 "value"
            value <== 9
            context.io.fileInput "input.txt" <| fun reader -> reader.t value
            context.print.t value

        generate "text-pair" <| fun context ->
            let first = context.var.i0 "first"
            let second = context.var.i0 "second"
            first <== 3
            second <== 4
            context.io.fileOutput "pair.txt" <| fun writer ->
                writer.tt (iv first ++ second)
            first <== 0
            second <== 0
            context.io.fileInput "pair.txt" <| fun reader ->
                reader.tt (iv first ++ second)
            context.print.t (first + second)

        generate "binary-reader" <| fun context ->
            let value = context.var.i0 "value"
            value <== 9
            context.io.binfileInput "input.bin" <| fun reader -> reader.b value
            context.print.t value

    let private generateSingularSolve outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "singular-solve-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let rhs = context.var.d1 "rhs"
            matrix.allocate(2, 2)
            rhs.allocate 2
            for i in 0..1 do
                for j in 0..1 do matrix[i,j] <== 0.0
                rhs[i] <== 1.0
            context.la.solve_simuleq(matrix, rhs)
            context.print.t rhs[0]

    let private generateBiCgStabCases outputRoot (directoryName, language) =
        let generate caseName code =
            let outputDirectory = Path.Combine(outputRoot, "bicgstab-" + caseName + "-" + directoryName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [language] outputDirectory "smoke" "1.0" code

        generate "identity" <| fun context ->
            let rhs = context.var.z1("rhs", 1)
            let solution = context.var.z1("solution", 1)
            rhs[0] <== 1
            solution[0] <== 0
            simuleq.BiCGSTAB context rhs solution 1e-8 10
                (fun (result,input) -> result[0] <== input[0]) None
            context.print.t (asm.abs solution[0])

        for caseName, magnitude in ["large", 1e200; "small", 1e-200] do
            generate caseName <| fun context ->
                let rhs = context.var.z1("rhs", 1)
                let solution = context.var.z1("solution", 1)
                rhs[0] <== magnitude
                solution[0] <== 0
                simuleq.BiCGSTAB context rhs solution 1e-8 10
                    (fun (result,input) -> result[0] <== input[0]) None
                context.print.t (asm.abs solution[0])

        generate "residual-cancellation" <| fun context ->
            let rhs = context.var.z1("rhs", 1)
            let solution = context.var.z1("solution", 1)
            rhs[0] <== 1e308
            solution[0] <== -1e308
            simuleq.BiCGSTAB context rhs solution 1e-8 10
                (fun (result,input) -> result[0] <== input[0]) None
            context.print.t (asm.abs solution[0])

        generate "solution-overflow" <| fun context ->
            let rhs = context.var.z1("rhs", 1)
            let solution = context.var.z1("solution", 1)
            rhs[0] <== 1e200
            solution[0] <== 0
            simuleq.BiCGSTAB context rhs solution 1e-8 10
                (fun (result,input) -> result[0] <== 1e-200 * input[0]) None

        generate "breakdown" <| fun context ->
            let rhs = context.var.z1("rhs", 1)
            let solution = context.var.z1("solution", 1)
            rhs[0] <== 1
            solution[0] <== 0
            simuleq.BiCGSTAB context rhs solution 1e-8 10
                (fun (result,_) -> result[0] <== 0) None

        generate "diagonal" <| fun context ->
            let rhs = context.var.z1("rhs", 2)
            let solution = context.var.z1("solution", 2)
            rhs[0] <== 1
            rhs[1] <== 1
            solution[0] <== 0
            solution[1] <== 0
            simuleq.BiCGSTAB context rhs solution 1e-12 10
                (fun (result,input) ->
                    result[0] <== input[0]
                    result[1] <== 2 * input[1]) None
            context.print.t (asm.abs solution[1])

        generate "limit" <| fun context ->
            let rhs = context.var.z1("rhs", 2)
            let solution = context.var.z1("solution", 2)
            rhs[0] <== 1
            rhs[1] <== 1
            solution[0] <== 0
            solution[1] <== 0
            simuleq.BiCGSTAB context rhs solution 1e-12 1
                (fun (result,input) ->
                    result[0] <== input[0]
                    result[1] <== 2 * input[1]) None

    let private generateAssociatedLegendreCases outputRoot (directoryName, language) =
        let generate caseName l m code =
            let outputDirectory = Path.Combine(outputRoot, "legendre-" + caseName + "-" + directoryName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
                let result = context.var.d0 "result"
                context.math.aplgndr result (I l, I m, D 0.5)
                code context result

        generate "valid" 2 0 (fun context result -> context.print.t result)
        generate "invalid" 0 1 (fun _ _ -> ())

    let private generateComplexSplineNonFinite outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "spline-c-complex-non-finite-y")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [C99] outputDirectory "smoke" "1.0" <| fun context ->
            let spline = context.interpolate.splineComplex(true)
            spline.X.allocate 2
            spline.Y.allocate 2
            spline.X[0] <== 0.0
            spline.X[1] <== 1.0
            spline.Y[0] <== complex0(Cpx(0.0, 0.0))
            spline.Y[1] <== complex0(Cpx(1.0, Double.NaN))
            spline.set()

    let private generateLogicalRegressionCases outputRoot (directoryName, language) =
        let generate caseName code =
            let outputDirectory = Path.Combine(outputRoot, caseName + "-" + directoryName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [language] outputDirectory "smoke" "1.0" (fun context ->
                if language = JavaScript then context.writein "globalThis.print = console.log;"
                code context)

        generate "logical-evaluation" <| fun context ->
            let flag = context.var.i0 "flag"
            let denominator = context.var.i0 "denominator"
            let a = context.var.i0 "a"
            let b = context.var.i0 "b"
            let d = context.var.i0 "d"
            let e = context.var.i0 "e"
            let output condition = context.print.t (int0(IfEl(condition,Int 1,Int 0),context))
            a <== 1
            b <== 1
            d <== 2
            e <== 2
            output (Eq(Eq(a.Expr,b.Expr),Eq(d.Expr,e.Expr)))
            output (NEq(Eq(a.Expr,b.Expr),Eq(d.Expr,e.Expr)))
            e <== 3
            output (Eq(Eq(a.Expr,b.Expr),Eq(d.Expr,e.Expr)))
            output (NEq(Eq(a.Expr,b.Expr),Eq(d.Expr,e.Expr)))
            for choice in [0;1] do
                flag <== choice
                denominator <== 0
                let condition = Eq(flag.Expr,Int 1)
                let dangerous = Div(It 4,Int 1,denominator.Expr)
                let andOperand = Eq(IfEl(condition,Int 1,dangerous),Int 1)
                let orOperand = Eq(IfEl(condition,dangerous,Int 1),Int 1)
                output (AND [condition;andOperand])
                output (OR [condition;orOperand])
                // Also cover nested logical nodes and statements inside arithmetic operands.
                output (OR [NEq(flag.Expr,Int 1);AND [condition;andOperand]])
                let wrapped = Eq(Add(It 4,Int 2,IfEl(condition,Int 1,dangerous)),Int 3)
                output (AND [condition;wrapped])
            denominator <== 1
            flag <== 1
            output (AND [Eq(flag.Expr,Int 1);Eq(Div(It 4,Int 1,denominator.Expr),Int 1)])
            if language <> JavaScript && language <> PHP then
                let x = context.var.d0 "x"
                x <== 3.0
                let coefficient = complex0(Cpx(1.0,2.0),context)
                let derivative = asm.diff(coefficient * x,x)
                context.print.t derivative.re
                context.print.t derivative.im
                context.print.t (asm.diff(coefficient,x)).re

        generate "logical-control-flow" <| fun context ->
            let flag = context.var.i0 "flag"
            let denominator = context.var.i0 "denominator"
            let count = context.var.i0 "count"
            let condition = Eq(flag.Expr,Int 1)
            let dangerous = Div(It 4,Int 1,denominator.Expr)
            let operand = Eq(IfEl(condition,Int 1,dangerous),Int 1)
            flag <== 1
            denominator <== 0
            count <== 0
            expr.whiledo context (AND [condition;operand]) (fun () ->
                count.inc()
                flag <== 0)
            context.print.t count
            // The condition must be evaluated only when its preceding branches fail.
            for choice in [0;1;2] do
                flag <== choice
                expr.branch context (fun (ifCode,elseIfCode,elseCode) ->
                    ifCode (Eq(flag.Expr,Int 0)) (fun () -> context.print.t (I 10))
                    elseIfCode (AND [condition;operand]) (fun () -> context.print.t (I 20))
                    elseIfCode (Eq(flag.Expr,Int 2)) (fun () -> context.print.t (I 30))
                    elseCode (fun () -> context.print.t (I 40)))
            flag <== 0
            let sum = Sum(It 4,Int 0,Int 1,fun _ -> dangerous)
            let skipped = AND [condition;Eq(sum,Int 0)]
            context.print.t (int0(IfEl(skipped,Int 1,Int 0),context))
            // Make unnecessary evaluation observable even on JavaScript, where
            // division by zero produces Infinity rather than throwing.
            count <== 0
            let counted = Eq(Let(It 4,NaN,Int 1,fun value -> count.inc(); value),Int 1)
            for choice in [0;1] do
                flag <== choice
                for predicate in [AND [condition;counted];OR [condition;counted]] do
                    context.print.t (int0(IfEl(predicate,Int 1,Int 0),context))
                    context.print.t count

    let private generateArithmeticRegressions outputRoot (directoryName,language) =
        let nativeComplex = language=C99 || language=Fortran || language=Python
        let generate name code =
            let directory = Path.Combine(outputRoot,name+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1.0" (fun context ->
                if language=JavaScript then context.writein "globalThis.print = console.log;"
                code context)
        let newline (context:Aqualis) = if language=PHP then context.php.echo "\n"
        generate "promoted-arithmetic" (fun context ->
            let a,b = context.var.i0 "a",context.var.i0 "b"
            for domain in (if nativeComplex then [Dt;Zt] else [Dt]) do
                for operation,left,right in
                    [(fun t x y -> Add(t,x,y)),Int32.MaxValue,1
                     (fun t x y -> Sub(t,x,y)),Int32.MinValue,1
                     (fun t x y -> Mul(t,x,y)),50000,50000] do
                    a <== left
                    b <== right
                    for x,y in [Int left,Int right;a.Expr,b.Expr] do
                        let value = operation domain x y
                        if domain=Dt then context.print.t (double0(value,context))
                        else
                            let z = complex0(value,context)
                            context.print.t z.re
                            context.print.t z.im
                        newline context)
        generate "safe-remainder" (fun context ->
            let a,b = context.var.i0 "a",context.var.i0 "b"
            for left,right in [Int32.MinValue,-1;Int32.MinValue,1;Int32.MinValue,3;Int32.MinValue,Int32.MinValue;Int32.MaxValue,-1;-7,3;7,-3;-7,-3;0,-1] do
                a <== left
                b <== right
                for dividend,divisor in [Int left,Int right;a.Expr,b.Expr] do
                    context.print.t (int0(Mod(It 4,dividend,divisor),context))
                    newline context
            let calls = context.var.i0 "calls"
            calls <== 0
            let once value = Let(It 4,NaN,Int value,fun x -> calls.inc(); x)
            context.print.t (int0(Mod(It 4,once Int32.MinValue,once -1),context))
            newline context
            context.print.t calls
            newline context)
        if language=C99 || language=Fortran then
            generate "remainder-zero" (fun context ->
                let divisor = context.var.i0 "divisor"
                divisor <== 0
                context.print.t (int0(Mod(It 4,Int 7,divisor.Expr),context)))
        generate "zero-product-effects" (fun context ->
            let calls = context.var.i0 "calls"
            for domain in (if nativeComplex then [It 4;Dt;Zt] else [It 4;Dt]) do
                for useSum in [true;false] do
                    for zeroOnLeft in [true;false] do
                        calls <== 0
                        let effect =
                            if useSum then Sum(It 4,Int 0,Int 2,fun _ -> calls.inc(); Int 1)
                            else Let(It 4,NaN,Int 1,fun value -> calls.inc(); value)
                        let value = if zeroOnLeft then Mul(domain,Int 0,effect) else Mul(domain,effect,Int 0)
                        if domain=Zt then context.print.t (complex0(value,context)).re
                        else context.print.t (double0((if domain=Dt then value else ToDbl value),context))
                        newline context
                        context.print.t calls
                        newline context)

    let private generateIntegerDivisionBoundaries outputRoot (directoryName,language) =
        for mode in ["valid";"overflow";"zero";"literal-minus-one"] do
            let directory = Path.Combine(outputRoot,"integer-division-"+mode+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1.0" (fun context ->
                if language=JavaScript then context.writein "globalThis.print = console.log;"
                let a,b = context.var.i0 "a",context.var.i0 "b"
                let output value =
                    context.print.t (int0(value,context))
                    if language=PHP then context.php.echo "\n"
                if mode="valid" then
                    for dividend,divisor in [System.Int32.MinValue,1; System.Int32.MinValue,2; System.Int32.MinValue,System.Int32.MinValue; System.Int32.MaxValue,-1; -7,3; 7,-3; -7,-3; 0,-1] do
                        a <== dividend
                        b <== divisor
                        output (Div(It 4,a.Expr,b.Expr))
                    // Function arguments must each be evaluated exactly once.
                    let calls = context.var.i0 "calls"
                    calls <== 0
                    let once value = Let(It 4,NaN,Int value,fun x -> calls.inc(); x)
                    output (Div(It 4,once -7,once 3))
                    output calls.Expr
                else
                    a <== System.Int32.MinValue
                    b <== (if mode="zero" then 0 else -1)
                    output (Div(It 4,a.Expr,if mode="literal-minus-one" then Int -1 else b.Expr)))

    let private generateFrozenLoopBounds outputRoot (directoryName,language) =
        let directory = Path.Combine(outputRoot,"frozen-loop-bounds-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1.0" (fun context ->
            if language=JavaScript then context.writein "globalThis.print = console.log;"
            let last = context.var.i0 "last"
            let count = context.var.i0 "count"
            let output (value:int0) =
                context.print.t value
                if language=PHP then context.php.echo "\n"
            let guard () =
                context.br.if1 (count .> 12) (fun () ->
                    match language with
                    |C99 -> context.writein "exit(EXIT_FAILURE);"
                    |Fortran -> context.writein "error stop 'loop bounds were not frozen'"
                    |Python -> context.writein "raise AssertionError('loop bounds were not frozen')"
                    |JavaScript -> context.writein "throw new Error('loop bounds were not frozen');"
                    |_ -> context.php.phpcode (fun () -> context.writein "throw new RuntimeException('loop bounds were not frozen');"))
            for variant in ["plain";"named";"exit";"named-exit";"early";"count";"sum"] do
                for change in [1;-1] do
                    last <== (if variant="count" then 3 else 2)
                    count <== 0
                    let body (_:int0) = count.inc(); last <== last+change; guard()
                    let suffix = if change=1 then "Grow" else "Shrink"
                    match variant with
                    |"plain" -> context.iter.range(I 0,last) body
                    |"named" -> context.iter.range("named"+suffix,I 0,last) body
                    |"exit" -> context.iter.range_exit(I 0,last) (fun (_,i) -> body i)
                    |"named-exit" -> context.iter.range_exit("exit"+suffix,I 0,last) (fun (_,i) -> body i)
                    |"early" -> context.iter.range_exit(I 0,last) (fun (exit,i) -> body i; exit())
                    |"count" -> context.iter.num last body
                    |_ -> output (asm.iSum(I 0,last) (fun i -> body i; I 1))
                    output count
            let innerLast = context.var.i0 "innerLast"
            last <== 2
            count <== 0
            context.iter.range(I 0,last) (fun _ ->
                last.inc()
                innerLast <== 1
                context.iter.range(I 0,innerLast) (fun _ -> count.inc(); innerLast.inc(); guard()))
            output count
            if language=C99 || language=Fortran then
                let first = context.var.i0 "first"
                first <== 0
                last <== 2
                count <== 0
                context.omp.reduction_th(2,count,"+") (fun parallelContext ->
                    parallelContext.varPrivate.setVar(It 4,A0,innerLast.code,"")
                    parallelContext.iter.range(first,last) (fun i ->
                        innerLast <== i
                        parallelContext.iter.range(I 0,innerLast) (fun _ -> count.inc(); innerLast.inc())))
                output count)

    let private generateAssignmentRegressionCases outputRoot (directoryName, language) =
        let native = language <> JavaScript && language <> PHP
        let generate name (code:Aqualis -> (INum0 -> unit) -> unit) =
            let directory = Path.Combine(outputRoot,name+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1.0" (fun context ->
                if language=JavaScript then context.writein "globalThis.print = console.log;"
                let output (value:INum0) =
                    context.print.tt (exprString([RNvr(value.Expr,value.Context)],context))
                    if language=PHP then context.php.echo "\n"
                code context output)

        if language <> PHP then generate "multidimensional-overlap" (fun context output ->
            let i2 = context.var.i2("integers2",3,2)
            let d2 = context.var.d2("reals2",3,2)
            let i3 = context.var.i3("integers3",3,2,1)
            let d3 = context.var.d3("reals3",3,2,1)
            let complexArrays =
                if native then Some(context.var.z2("complex2",3,2),context.var.z3("complex3",3,2,1))
                else None
            for reverse in [false;true] do
                for j in 0..1 do
                    for i in 0..2 do
                        let value = 10*j+i+1
                        i2[i,j] <== value
                        d2[i,j] <== double value
                        i3[i,j,0] <== value
                        d3[i,j,0] <== double value
                        complexArrays |> Option.iter (fun (z2,z3) ->
                            let z = complex0(Cpx(double value,-double value),context)
                            z2[i,j] <== z
                            z3[i,j,0] <== z)
                let destination,source = if reverse then (0,1),(1,2) else (1,2),(0,1)
                i2[destination,()] <== i2[source,()]
                d2[destination,()] <== d2[source,()]
                i3[destination,(),()] <== i3[source,(),()]
                d3[destination,(),()] <== d3[source,(),()]
                complexArrays |> Option.iter (fun (z2,z3) ->
                    z2[destination,()] <== z2[source,()]
                    z3[destination,(),()] <== z3[source,(),()])
                for j in 0..1 do
                    for i in 0..2 do
                        output i2[i,j]
                        output d2[i,j]
                        output i3[i,j,0]
                        output d3[i,j,0]
                        complexArrays |> Option.iter (fun (z2,z3) ->
                            output z2[i,j].re
                            output z2[i,j].im
                            output z3[i,j,0].re
                            output z3[i,j,0].im))

        if language = PHP then
            generate "scalar-broadcast-once" (fun context output ->
                let integers = context.var.ip1("integers",[1;2;3])
                let reals = context.var.dp1("reals",[1.0;2.0;3.0])
                for view in [false;true] do
                    for i in 0..2 do
                        integers[i] <== i+1
                        reals[i] <== double(i+1)
                    if view then
                        integers[(0,2)] <== integers[0]+integers[1]
                        reals[(0,2)] <== reals[0]+reals[1]
                    else
                        integers <== integers[0]+integers[1]
                        reals <== reals[0]+reals[1]
                    for i in 0..2 do
                        output integers[i]
                        output reals[i]
                    let count = context.var.i0 (if view then "viewCount" else "count")
                    count <== 0
                    let counted = int0(Let(It 4,NaN,Int 7,fun value -> count.inc(); value),context)
                    if view then integers[(0,2)] <== counted else integers <== counted
                    output count)
        else generate "scalar-broadcast-once" (fun context output ->
            let integers = context.var.i1("integers",3)
            let reals = context.var.d1("reals",3)
            let matrix = context.var.d2("matrix",3,1)
            let tensor = context.var.d3("tensor",3,1,1)
            let complexArrays =
                if native then Some(context.var.z1("complex1",3),context.var.z2("complex2",3,1),context.var.z3("complex3",3,1,1))
                else None
            for view in [false;true] do
                for i in 0..2 do
                    integers[i] <== i+1
                    reals[i] <== double(i+1)
                    matrix[i,0] <== double(i+1)
                    tensor[i,0,0] <== double(i+1)
                    complexArrays |> Option.iter (fun (z1,z2,z3) ->
                        let z = complex0(Cpx(double(i+1),-double(i+1)),context)
                        z1[i] <== z
                        z2[i,0] <== z
                        z3[i,0,0] <== z)
                if view then
                    integers[(0,2)] <== integers[0]+integers[1]
                    reals[(0,2)] <== reals[0]+reals[1]
                    matrix[(0,2),()] <== matrix[0,0]+matrix[1,0]
                    tensor[(0,2),(),()] <== tensor[0,0,0]+tensor[1,0,0]
                else
                    integers <== integers[0]+integers[1]
                    reals <== reals[0]+reals[1]
                    matrix <== matrix[0,0]+matrix[1,0]
                    tensor <== tensor[0,0,0]+tensor[1,0,0]
                complexArrays |> Option.iter (fun (z1,z2,z3) ->
                    if view then
                        z1[(0,2)] <== z1[0]+z1[1]
                        z2[(0,2),()] <== z2[0,0]+z2[1,0]
                        z3[(0,2),(),()] <== z3[0,0,0]+z3[1,0,0]
                    else
                        z1 <== z1[0]+z1[1]
                        z2 <== z2[0,0]+z2[1,0]
                        z3 <== z3[0,0,0]+z3[1,0,0])
                for i in 0..2 do
                    output integers[i]
                    output reals[i]
                    output matrix[i,0]
                    output tensor[i,0,0]
                    complexArrays |> Option.iter (fun (z1,z2,z3) ->
                        output z1[i].re
                        output z1[i].im
                        output z2[i,0].re
                        output z2[i,0].im
                        output z3[i,0,0].re
                        output z3[i,0,0].im)
                let count = context.var.i0 (if view then "viewCount" else "count")
                count <== 0
                let counted = int0(Let(It 4,NaN,Int 7,fun value -> count.inc(); value),context)
                if view then integers[(0,2)] <== counted else integers <== counted
                output count)

    let private generateRegressionCases outputRoot (directoryName, language) =
        let generate caseName code =
            let outputDirectory = Path.Combine(outputRoot, caseName + "-" + directoryName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [language] outputDirectory "smoke" "1.0" code

        generate "promoted-power" <| fun context ->
            let baseValue = context.var.i0 "baseValue"
            for value,exponent in [2,31;-2,31;2,-31;1,System.Int32.MaxValue] do
                baseValue <== value
                for operand in [Int value;baseValue.Expr] do
                    context.print.t (double0(Pow(Dt,operand,Int exponent),context))
                    context.print.t (complex0(Pow(Zt,operand,Int exponent),context)).re
        if language=C99 || language=Fortran then
            generate "empty-parallel" <| fun context ->
                let count = context.var.i0 "count"
                count <== 0
                for first,last in [0,-1;3,1] do
                    context.omp.parallelize (fun parallelContext ->
                        parallelContext.iter.range(first,last) (fun _ -> count.inc()))
                context.print.t count

        generate "complex-constant-stability" <| fun context ->
            let z = context.var.z0 "z"
            let compare (value:expr) (operation:complex0 -> complex0) =
                z <== complex0(value,context)
                let folded = operation (complex0(value,context))
                let runtime = operation z
                context.print.t folded.re
                context.print.t folded.im
                context.print.t runtime.re
                context.print.t runtime.im
            for re,im in [1.7e308,1.7e308; -1.7e308,1.7e308; 1.7e308,-1.7e308; 1e-300,1e-300; 1e308,1.0; 1.0,1e-12] do
                compare (Cpx(re,im)) asm.log
                compare (Cpx(re,im)) asm.log10
            for re,im in [0.0,1e20;0.0,-1e20;1e20,1e20;-1e20,1e20;0.0,1e308;0.0,-1e308;1e-12,1e-12;1e-200,1.0;-1e-200,-1.0;0.3,0.4;-2.0,0.5] do
                compare (Cpx(re,im)) asm.atan

        generate "stable-quotient-derivative" <| fun context ->
            let x = context.var.d0 "x"
            for value in [-1e200;-1e-200;1e-200;1.0;1e200] do
                x <== value
                context.print.t (asm.diff(x/x,x))
                context.print.t (asm.diff((x+x)/x,x))
            x <== 1e200
            context.print.t (asm.diff(x/1e-200,x))
            context.print.t (asm.diff(1e200/x,x))
            x <== 1e-100
            context.print.t (asm.diff(1.0/x,x))
            x <== 1e100
            context.print.t (asm.diff(1.0/x,x))
            x <== 2.0
            context.print.t (asm.diff((x*x+1.0)/(x+1.0),x))
            let numerator = context.var.i0 "numerator"
            for value in [Int32.MinValue;Int32.MaxValue] do
                numerator <== value
                context.print.t (asm.diff(numerator/x,x))

        generate "array-view-products" <| fun context ->
            let matrix = context.var.d2("matrix",2,2)
            let identity = context.var.d2("identity",2,2)
            let vector = context.var.d1("vector",2)
            let complexVector = context.var.z1("complexVector",2)
            for i in 0..1 do
                for j in 0..1 do
                    matrix[i,j] <== double(2*i+j+1)
                    identity[i,j] <== (if i=j then 1.0 else 0.0)
            let resetReal () = vector[0] <== 1.0; vector[1] <== 2.0
            let resetComplex () =
                complexVector[0] <== complex0(Cpx(1.0,1.0),context)
                complexVector[1] <== complex0(Cpx(2.0,-1.0),context)
            let printComplex () =
                for i in 0..1 do
                    context.print.t complexVector[i].re
                    context.print.t complexVector[i].im
            resetReal()
            context.la.matmul(vector,matrix,vector[(0,1)])
            context.print.t vector[0]
            context.print.t vector[1]
            resetComplex()
            context.la.matmul(complexVector,matrix,complexVector[(0,1)])
            printComplex()
            let complexMatrix = context.var.z2("complexMatrix",2,2)
            for i in 0..1 do
                for j in 0..1 do complexMatrix[i,j] <== double(2*i+j+1)
            resetComplex()
            context.la.matmul(complexVector,complexMatrix,complexVector[(0,1)])
            printComplex()
            // This matrix expression reads the output vector's original contents.
            resetReal()
            resetComplex()
            let matrixView = complex2(Zt,Arx2(I 2,I 2,fun (_,j) -> complexVector[j].Expr),context)
            context.la.matmul(complexVector,matrixView,vector)
            printComplex()
            let storage = context.var.d1("storage",4)
            for i in 0..3 do storage[i] <== double(i+1)
            context.la.matmul(storage[(1,2)],matrix,storage[(0,1)])
            for i in 0..3 do context.print.t storage[i]
            context.la.matmul(matrix,matrix+matrix,identity)
            for i in 0..1 do
                for j in 0..1 do context.print.t matrix[i,j]

        generate "array-overlap-assignment" <| fun context ->
            let integers = context.var.i1("integers",4)
            let reals = context.var.d1("reals",4)
            let complexes = context.var.z1("complexes",4)
            let first = context.var.i0 "first"
            let last = context.var.i0 "last"
            first <== 1
            last <== 3
            for mode in 0..5 do
                for i in 0..3 do
                    integers[i] <== i+1
                    reals[i] <== double(i+1)
                    complexes[i] <== complex0(Cpx(double(i+1),-double(i+1)),context)
                match mode with
                |0 ->
                    integers[(1,3)] <== integers[(0,2)]
                    reals[(1,3)] <== reals[(0,2)]
                    complexes[(1,3)] <== complexes[(0,2)]
                |1 ->
                    integers[(0,2)] <== integers[(1,3)]
                    reals[(0,2)] <== reals[(1,3)]
                    complexes[(0,2)] <== complexes[(1,3)]
                |2 ->
                    integers[(0,3)] <== integers[(0,3)]
                    reals[(0,3)] <== reals[(0,3)]
                    complexes[(0,3)] <== complexes[(0,3)]
                |3 ->
                    integers[(0,1)] <== integers[(2,3)]
                    reals[(0,1)] <== reals[(2,3)]
                    complexes[(0,1)] <== complexes[(2,3)]
                |4 ->
                    integers[(1,3)] <== 2*integers[(0,2)]
                    reals[(1,3)] <== 2*reals[(0,2)]
                    complexes[(1,3)] <== 2*complexes[(0,2)]
                |_ ->
                    integers[(first,last)] <== integers[(0,2)]
                    reals[(first,last)] <== reals[(0,2)]
                    complexes[(first,last)] <== complexes[(0,2)]
                for i in 0..3 do
                    context.print.t integers[i]
                    context.print.t reals[i]
                    context.print.t complexes[i].re
                    context.print.t complexes[i].im

        generate "array-overlap-integer-width" <| fun context ->
            for width in [1;8] do
                let values = int1(context,It width,A1 3,"values"+string width,"")
                for i in 0..2 do values[i] <== i+1
                values[(1,2)] <== values[(0,1)]
                // Convert before printing, because scalar integer formatting is 32-bit.
                for i in 0..2 do context.print.t (asm.todouble values[i])

        generate "independent-power-derivative" <| fun context ->
            let x = context.var.d0 "x"
            let exponent = context.var.i0 "exponent"
            let realExponent = context.var.d0 "realExponent"
            for baseValue,power in [-2.0,3; -2.0,2; -2.0,-2; 0.0,3; 0.0,1; 0.0,0; 1.0,Int32.MinValue] do
                x <== baseValue
                exponent <== power
                context.print.t (asm.diff(asm.pow(x,exponent),x))
            x <== -2.0
            exponent <== 1
            context.print.t (asm.diff(asm.pow(x,exponent*2+1),x))
            realExponent <== 3.0
            context.print.t (asm.diff(asm.pow(x,realExponent),x))
            x <== 4.0
            realExponent <== 0.5
            context.print.t (asm.diff(asm.pow(x,realExponent),x))
            x <== 2.0
            context.print.t (asm.diff(asm.pow(x,x),x))
            x <== 0.0
            context.print.t (asm.diff(asm.pow(x,0),x))
            context.print.t (asm.diff(asm.pow(x,1),x))

        generate "complex-log10-grouping" <| fun context ->
            let z = context.var.z0 "z"
            for value in [Cpx(100.0,0.0);Cpx(0.0,1.0);Cpx(10.0,10.0)] do
                z <== complex0(value,context)
                let logarithm = asm.log10 z
                let inverse = 1.0 / logarithm
                let square = complex0.powr(logarithm,2)
                context.print.t inverse.re
                context.print.t inverse.im
                context.print.t square.re
                context.print.t square.im

        generate "conditional-promotion" <| fun context ->
            let flag = context.var.i0 "flag"
            let real = context.var.d0 "realResult"
            let complex = context.var.z0 "complexResult"
            for choice in [0;1] do
                flag <== choice
                let condition = Eq(flag.Expr,Int 1)
                real <== double0(IfEl(condition,Int 1,Dbl 2.5),context)
                context.print.t real
                real <== double0(IfEl(condition,Dbl 2.5,Int 1),context)
                context.print.t real
                complex <== complex0(IfEl(condition,Dbl 1.0,Cpx(2.0,3.0)),context)
                context.print.t complex.re
                context.print.t complex.im
            flag <== 7
            context.print.t (double0(IfEl(True,flag.Expr,Dbl 2.5),context))
            // The selected branch must retain complex type without evaluating an invalid unused branch.
            complex <== complex0(IfEl(True,flag.Expr,Div(Zt,Int 1,Int 0)),context)
            context.print.t complex.re
            context.print.t complex.im

        generate "integer-power-parity" <| fun context ->
            let baseValue = context.var.i1("baseValues",1)
            let exponent = context.var.i1("exponents",1)
            for b,e in [2,-3; -1,-3; -1,Int32.MinValue; -2,31; 2,0] do
                baseValue[0] <== b
                exponent[0] <== e
                context.print.t (asm.todouble(int0.powr(I b,I e)))
                context.print.t (asm.todouble(int0.powr(baseValue[0],exponent[0])))

        for variant in ["plain";"named";"exit";"early";"sum";"static";"static-exit";"static-sum"] do
            for name,first,last in ["max",Int32.MaxValue,Int32.MaxValue; "pair",Int32.MaxValue-1,Int32.MaxValue; "min",Int32.MinValue,Int32.MinValue; "empty",Int32.MaxValue,Int32.MaxValue-1] do
                generate ($"range-boundary-{variant}-{name}") <| fun context ->
                    let firstValue = context.var.i0 "firstValue"
                    let lastValue = context.var.i0 "lastValue"
                    let count = context.var.i0 "count"
                    let sum = context.var.i0 "sum"
                    firstValue <== first
                    lastValue <== last
                    count <== 0
                    let body (index:int0) =
                        count.inc()
                        context.br.if1 (count .> 2) (fun () ->
                            match language with
                            |C99 -> context.writein "exit(EXIT_FAILURE);"
                            |Fortran -> context.writein "error stop 'range overrun'"
                            |_ -> context.writein "raise AssertionError('range overrun')")
                        context.br.if1 (Or [index .< firstValue; index .> lastValue]) (fun () ->
                            match language with
                            |C99 -> context.writein "exit(EXIT_FAILURE);"
                            |Fortran -> context.writein "error stop 'invalid loop index'"
                            |_ -> context.writein "raise AssertionError('invalid loop index')")
                    match variant with
                    |"plain" -> context.iter.range(firstValue,lastValue) body
                    |"named" -> context.iter.range("namedIndex",firstValue,lastValue) body
                    |"exit" -> context.iter.range_exit(firstValue,lastValue) (fun (_,index) -> body index)
                    |"early" -> context.iter.range_exit(firstValue,lastValue) (fun (exit,index) -> body index; exit())
                    |"static" -> context.iter.range(first,last) body
                    |"static-exit" -> context.iter.range_exit(I first,I last) (fun (_,index) -> body index)
                    |"static-sum" ->
                        sum <== asm.iSum(first,last) (fun index -> body index; I 1)
                        context.print.t sum
                    |_ ->
                        sum <== asm.iSum(firstValue,lastValue) (fun index -> body index; I 1)
                        context.print.t sum
                    context.print.t count

        if language = C99 || language = Fortran then
            generate "range-boundary-parallel" <| fun context ->
                let first = context.var.i0 "first"
                let last = context.var.i0 "last"
                let count = context.var.i0 "count"
                first <== Int32.MaxValue-1
                last <== Int32.MaxValue
                count <== 0
                context.omp.reduction_th(2,count,"+") (fun parallelContext ->
                    parallelContext.iter.range(first,last) (fun _ -> count.inc()))
                context.print.t count

        generate "typed-integer-math" <| fun context ->
            let x = context.var.i0 "value"
            let exponent = context.var.i0 "exponent"
            x <== 2
            exponent <== 3
            context.print.t (int0.powr(x,exponent))
            context.print.t (int0.powr(x,exponent) % I 3)
            context.print.t (asm.sqrt x)
            context.print.t (asm.exp x)
            context.print.t (asm.log x)
            context.print.t (asm.log10 x)
            context.print.t (asm.sin x)
            context.print.t (asm.cos x)
            context.print.t (asm.tan x)
            context.print.t (asm.atan x)
            x <== 0
            context.print.t (asm.asin x)
            context.print.t (asm.acos x)

        if language = C99 || language = Python then
            for name,baseValue,exponent in ["overflow",2,31; "invalid",0,-1; "negative",2,-3; "boundary",-2,31] do
                generate ("checked-power-"+name) <| fun context ->
                    let x = context.var.i0 "value"
                    let e = context.var.i0 "exponent"
                    x <== baseValue
                    e <== exponent
                    context.print.t (int0.powr(x,e))

        for rank in [1;2;3] do
            for kind in ["int";"real"] do
                for maximum in [true;false] do
                    generate ($"minmax-alias-{rank}-{kind}-{maximum}") <| fun context ->
                        let values = if maximum then [1;3;5] else [5;3;1]
                        let index = context.var.i0 "index"
                        match rank,kind with
                        |1,"int" ->
                            let a = context.var.i1("values",3)
                            values |> List.iteri (fun i value -> a[i] <== value)
                            if maximum then asm.max(a,a[2],Some a[0]) else asm.min(a,a[2],Some a[0])
                            context.print.t a[2]
                            context.print.t a[0]
                        |2,"int" ->
                            let a = context.var.i2("values",1,3)
                            values |> List.iteri (fun i value -> a[0,i] <== value)
                            if maximum then asm.max(a,a[0,2],None,Some a[0,0]) else asm.min(a,a[0,2],None,Some a[0,0])
                            context.print.t a[0,2]
                            context.print.t a[0,0]
                        |3,"int" ->
                            let a = context.var.i3("values",1,1,3)
                            values |> List.iteri (fun i value -> a[0,0,i] <== value)
                            if maximum then asm.max(a,a[0,0,2],None,None,Some a[0,0,0]) else asm.min(a,a[0,0,2],None,None,Some a[0,0,0])
                            context.print.t a[0,0,2]
                            context.print.t a[0,0,0]
                        |1,_ ->
                            let a = context.var.d1("values",3)
                            values |> List.iteri (fun i value -> a[i] <== float value)
                            if maximum then asm.max(a,a[2],Some index) else asm.min(a,a[2],Some index)
                            context.print.t a[2]
                            context.print.t index
                        |2,_ ->
                            let a = context.var.d2("values",1,3)
                            values |> List.iteri (fun i value -> a[0,i] <== float value)
                            if maximum then asm.max(a,a[0,2],None,Some index) else asm.min(a,a[0,2],None,Some index)
                            context.print.t a[0,2]
                            context.print.t index
                        |_ ->
                            let a = context.var.d3("values",1,1,3)
                            values |> List.iteri (fun i value -> a[0,0,i] <== float value)
                            if maximum then asm.max(a,a[0,0,2],None,None,Some index) else asm.min(a,a[0,0,2],None,None,Some index)
                            context.print.t a[0,0,2]
                            context.print.t index

        for dimensions in [2;3] do
            for name,magnitude in ["large",1e200; "small",1e-200; "huge",1e308; "tiny",1e-308; "zero",0.0; "nonfinite",Double.PositiveInfinity] do
                generate ($"geometry-norm-{dimensions}-{name}") <| fun context ->
                    if dimensions = 2 then
                        let p = geometry.point2("point",context)
                        p.x <== magnitude
                        p.y <== -magnitude
                        if magnitude > 0.0 && Double.IsFinite magnitude then context.print.t (p.abs/magnitude)
                        p.normalize()
                        context.print.t p.x
                        context.print.t p.y
                    else
                        let p = geometry.point3("point",context)
                        p.x <== magnitude
                        p.y <== -magnitude
                        p.z <== magnitude
                        if magnitude > 0.0 && Double.IsFinite magnitude then context.print.t (p.abs/magnitude)
                        p.normalize()
                        context.print.t p.x
                        context.print.t p.y
                        context.print.t p.z

        generate "nested-powers" <| fun context ->
            let x = context.var.i0 "baseValue"
            let left = context.var.i0 "left"
            let right = context.var.i0 "right"
            x <== 2
            left <== int0.powr(int0.powr(x,I 2),I 3)
            right <== int0.powr(x,int0.powr(I 2,I 3))
            context.print.t left
            context.print.t right
            let z = context.var.z0 "complexBase"
            z <== complex0(Cpx(1.0,1.0))
            context.print.t (complex0.powr(complex0.powr(z,I 2),I 3)).im

        generate "minimum-integer-arithmetic" <| fun context ->
            let x = context.var.i0 "value"
            let result = context.var.i0 "result"
            let minimum = I Int32.MinValue
            x <== 1
            result <== x+minimum
            context.print.t result
            x <== -1
            result <== x-minimum
            context.print.t result
            result <== minimum-x
            context.print.t result

        for name,iterations,expansions,objective in
            ["reject-worse",1,64,(fun (value:double0) (point:double1) -> value <== point[0]*point[0]);
             "reject-worse-zero",0,64,(fun value point -> value <== point[0]*point[0]);
             "retain-best",0,64,(fun value point -> value <== (point[0]-1.0)*(point[0]-1.0));
             "bracket-best",1,0,(fun value point -> value <== -point[0])] do
            generate ("findmin-"+name) <| fun context ->
                let point = context.var.d1("position",1)
                let direction = context.var.d1("direction",1)
                point[0] <== (if name.StartsWith("reject") then 3.0 else 0.0)
                direction[0] <== (if name.StartsWith("reject") then -1.0 else 1.0)
                // In-place output must not overwrite the saved initial/best point.
                context.optimization.findminWithBracketLimit (iterations,expansions) (point,direction)
                    (D (if name.StartsWith("reject") then 100.0 else 1.0)) objective point
                context.print.t point[0]

        for mode in ["gradient"; "cg1"; "cg2"; "quasi"; "boundary"; "step"; "objective"; "limit"; "newton"; "last"; "stationary"; "singular"] do
            generate ("optimization-"+mode) <| fun context ->
                let x = context.var.d1("position",1)
                let status = context.var.i0 "termination"
                let calls = context.var.i0 "steps"
                x[0] <== (if List.contains mode ["gradient"; "cg1"; "cg2"; "quasi"] then 1e-10 elif mode = "boundary" then 5e-9 elif mode = "stationary" then 0.0 else 3.0)
                calls <== 0
                let options =
                    { OptimizationConvergence.Default with
                        StepTolerance = if mode = "step" then Some 10.0 else None
                        ObjectiveTolerance = if mode = "objective" then Some 100.0 else None }
                let f (value:double0) (point:double1) = value <== point[0]*point[0]
                let df (gradient:double1) (point:double1) = gradient[0] <== 2.0*point[0]
                // Preserve the existing initial-point callback as well as completed steps.
                let callback = Some(fun (_:int0,_:double1) -> calls.inc())
                if mode = "cg1" then
                    context.optimization.findmin_ConjugateGradient1WithConvergence (5,40,64) (options,status) x (D 1.0) f df
                        (fun h _ -> h[0,0] <== 2.0) callback
                elif mode = "cg2" then
                    context.optimization.findmin_ConjugateGradient2WithConvergence (5,40,64) (options,status) x (D 1.0) f df callback
                elif mode = "quasi" then
                    context.optimization.findmin_quasiNewtonWithConvergence (5,40,64) (options,status) x (D 1.0) f df callback
                elif List.contains mode ["newton"; "last"; "stationary"; "singular"] then
                    context.optimization.findmin_NewtonWithConvergence ((if mode = "last" then 1 else 5),40,64) (options,status) x (D 1.0) f df
                        (fun h _ -> h[0,0] <== (if mode = "stationary" || mode = "singular" then 0.0 else 2.0)) callback
                else
                    context.optimization.findmin_GradientDescentWithConvergence
                        ((if mode = "limit" then 0 else 5),40,64) (options,status) x (D 1.0) f df callback
                context.print.t status
                context.print.t x[0]
                context.print.t calls

        generate "array-shape-vector" <| fun context ->
            let target = context.var.i1 "target"
            let source = context.var.i1 "source"
            target.allocate 2
            source.allocate 1
            target <== source

        generate "array-shape-matrix" <| fun context ->
            let target = context.var.i2 "target"
            let source = context.var.i2 "source"
            target.allocate(2, 2)
            source.allocate(2, 1)
            target <== source

        generate "array-shape-tensor" <| fun context ->
            let target = context.var.i3 "target"
            let source = context.var.i3 "source"
            target.allocate(2, 2, 2)
            source.allocate(2, 2, 1)
            target <== source

        generate "array-shape-expression" <| fun context ->
            let target = context.var.i1 "target"
            let source = context.var.i1 "source"
            target.allocate 2
            source.allocate 1
            let result = target + source
            target <== result

        generate "minmax-empty-vector" <| fun context ->
            let source = context.var.i1 "source"
            let result = context.var.i0 "result"
            asm.max(source, result, None)

        generate "minmax-empty-matrix" <| fun context ->
            let source = context.var.d2 "source"
            let result = context.var.d0 "result"
            asm.min(source, result, None, None)

        generate "minmax-empty-tensor" <| fun context ->
            let source = context.var.i3 "source"
            let result = context.var.i0 "result"
            asm.max(source, result, None, None, None)

        generate "linear-range-real" <| fun context ->
            let result = context.var.d0 "result"
            result <== 99.0
            let interpolation = context.interpolate.linearDouble("sample", [0.0; 1.0], [0.0; 10.0])
            interpolation.y (double0(Dbl 2.0)) (fun value -> result <== value)
            context.print.t result

        generate "linear-valid-real" <| fun context ->
            let result = context.var.d0 "result"
            let interpolation = context.interpolate.linearDouble("sample", [0.0; 1.0], [0.0; 10.0])
            interpolation.y (double0(Dbl 0.5)) (fun value -> result <== value)
            context.print.t result

        generate "linear-wide-x-real" <| fun context ->
            let interpolation = context.interpolate.linearDouble("sample", [-1e308; 1e308], [0.0; 1.0])
            interpolation.y (double0(Dbl 0.0)) context.print.t

        generate "linear-wide-y-real" <| fun context ->
            let interpolation = context.interpolate.linearDouble("sample", [0.0; 1.0], [1e308; -1e308])
            interpolation.y (double0(Dbl 0.5)) context.print.t

        generate "linear-wide-x-complex" <| fun context ->
            let interpolation = context.interpolate.linearComplex("sample", [-1e308; 1e308], [(0.0, 0.0); (1.0, 2.0)])
            interpolation.y (double0(Dbl 0.0)) (fun value -> context.print.t value.im)

        generate "linear-wide-y-complex" <| fun context ->
            let interpolation = context.interpolate.linearComplex("sample", [0.0; 1.0], [(1e308, 1e308); (-1e308, -1e308)])
            interpolation.y (double0(Dbl 0.5)) (fun value -> context.print.t value.re)

        generate "linear-range-complex" <| fun context ->
            let result = context.var.z0 "result"
            let interpolation = context.interpolate.linearComplex("sample", [0.0; 1.0], [(0.0, 0.0); (10.0, 1.0)])
            interpolation.y (double0(Dbl 2.0)) (fun value -> result <== value)
            context.print.t result

        generate "read-byte" <| fun context ->
            let value = context.var.i0 "value"
            let sum = context.var.i0 "sum"
            sum <== 0
            context.io.fileInput "bytes.dat" <| fun reader ->
                for _ in 1..5 do
                    reader.b value
                    sum <== sum + value
            context.print.t sum

        generate "matvec-alias" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let vector = context.var.d1 "vector"
            matrix.allocate(2, 2)
            vector.allocate 2
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 3.0
            vector[0] <== 3.0
            vector[1] <== 4.0
            context.la.matmul(vector, matrix, vector)
            context.print.t (vector[0] + vector[1])

        generate "matmul-alias" <| fun context ->
            let left = context.var.d2 "left"
            let right = context.var.d2 "right"
            left.allocate(2, 2)
            right.allocate(2, 2)
            left.clear()
            right.clear()
            left[0,0] <== 2.0
            left[1,1] <== 3.0
            right[0,0] <== 4.0
            right[1,1] <== 5.0
            context.la.matmul(left, left, right)
            context.print.t (left[0,0] + left[1,1])

        generate "matvec-short-input" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let vector = context.var.d1 "vector"
            let output = context.var.d1 "output"
            matrix.allocate(2, 3)
            vector.allocate 2
            output.allocate 2
            context.la.matmul(output, matrix, vector)

        generate "matvec-short-output" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let vector = context.var.d1 "vector"
            let output = context.var.d1 "output"
            matrix.allocate(2, 2)
            vector.allocate 2
            output.allocate 1
            context.la.matmul(output, matrix, vector)

        generate "matmul-inner-mismatch" <| fun context ->
            let left = context.var.d2 "left"
            let right = context.var.d2 "right"
            let output = context.var.d2 "output"
            left.allocate(2, 3)
            right.allocate(2, 2)
            output.allocate(2, 2)
            context.la.matmul(output, left, right)

        generate "matmul-small-output" <| fun context ->
            let left = context.var.d2 "left"
            let right = context.var.d2 "right"
            let output = context.var.d2 "output"
            left.allocate(2, 2)
            right.allocate(2, 2)
            output.allocate(1, 2)
            context.la.matmul(output, left, right)

        generate "dot-length-mismatch" <| fun context ->
            let left = context.var.d1 "left"
            let right = context.var.d1 "right"
            let output = context.var.d0 "output"
            left.allocate 2
            right.allocate 1
            context.la.dot(output, left, right)

        generate "dot-alias-real" <| fun context ->
            let left = context.var.d1 "left"
            let right = context.var.d1 "right"
            left.allocate 2
            right.allocate 2
            left[0] <== 2.0
            left[1] <== 3.0
            right[0] <== 4.0
            right[1] <== 5.0
            context.la.dot(left[0], left, right)
            context.print.t left[0]

        generate "dot-alias-complex" <| fun context ->
            let left = context.var.z1 "left"
            let right = context.var.z1 "right"
            left.allocate 2
            right.allocate 2
            left[0] <== complex0(Cpx(2.0, 0.0))
            left[1] <== complex0(Cpx(3.0, 0.0))
            right[0] <== complex0(Cpx(4.0, 0.0))
            right[1] <== complex0(Cpx(5.0, 0.0))
            context.la.dot(left[0], left, right)
            context.print.t left[0].re

        generate "norm-large" <| fun context ->
            let vector = context.var.d1 "vector"
            vector.allocate 2
            vector[0] <== 1e200
            vector[1] <== 1e200
            context.la.norm vector <| fun value -> context.print.t (value / 1e200)

        generate "norm-small" <| fun context ->
            let vector = context.var.d1 "vector"
            vector.allocate 2
            vector[0] <== 1e-200
            vector[1] <== 1e-200
            context.la.norm vector <| fun value -> context.print.t (value / 1e-200)

        generate "normalize-large" <| fun context ->
            let vector = context.var.d1 "vector"
            vector.allocate 2
            vector[0] <== 1e308
            vector[1] <== 1e308
            context.la.normalize vector
            context.print.t vector[0]

        generate "normalize-small-complex" <| fun context ->
            let vector = context.var.z1 "vector"
            vector.allocate 1
            vector[0] <== complex0(Cpx(1e-200, 1e-200))
            context.la.normalize vector
            context.print.t vector[0].re

        generate "findmin-short-direction" <| fun context ->
            let initial = context.var.d1 "initial"
            let direction = context.var.d1 "direction"
            let output = context.var.d1 "output"
            initial.allocate 2
            direction.allocate 1
            output.allocate 2
            context.optimization.findmin 1 (initial, direction) (D 1.0)
                (fun value point -> value <== point[0] * point[0]) output

        for caseName, value in ["round-positive", 1.8; "round-negative", -1.8] do
            generate caseName <| fun context ->
                let input = context.var.d0 "input"
                input <== value
                context.print.t input.round

        generate "negated-base-power" <| fun context ->
            let input = context.var.d0 "input"
            input <== 3.0
            context.print.t (asm.pow(-input, 2))

        generate "conjugate-sum" <| fun context ->
            let left = context.var.z0 "left"
            let right = context.var.z0 "right"
            left <== complex0(Cpx(1.0, 2.0))
            right <== complex0(Cpx(3.0, 4.0))
            context.print.t ((asm.conj(left + right)).im)

        generate "findmin-short-output" <| fun context ->
            let initial = context.var.d1 "initial"
            let direction = context.var.d1 "direction"
            let output = context.var.d1 "output"
            initial.allocate 2
            direction.allocate 2
            output.allocate 1
            context.optimization.findmin 1 (initial, direction) (D 1.0)
                (fun value point -> value <== point[0] * point[0]) output

        for caseName, directionValue in ["findmin-large-direction", 1e200; "findmin-small-direction", 1e-200] do
            generate caseName <| fun context ->
                let initial = context.var.d1 "initial"
                let direction = context.var.d1 "direction"
                let output = context.var.d1 "output"
                initial.allocate 1
                direction.allocate 1
                output.allocate 1
                initial[0] <== 0.0
                direction[0] <== directionValue
                context.optimization.findmin 0 (initial, direction) (D 1.0)
                    (fun value point -> value <== (point[0] - 1.0) * (point[0] - 1.0)) output
                context.print.t output[0]

        generate "findmin-huge-direction" <| fun context ->
            let initial = context.var.d1 "initial"
            let direction = context.var.d1 "direction"
            let output = context.var.d1 "output"
            initial.allocate 2
            direction.allocate 2
            output.allocate 2
            initial.clear()
            direction[0] <== 1e308
            direction[1] <== 1e308
            context.optimization.findmin 0 (initial, direction) (D 1.0)
                (fun value point -> value <== (point[0] - 1.0) * (point[0] - 1.0)) output
            context.print.t output[0]

        for caseName, nonfinite in ["findmin-nan-objective", Double.NaN; "findmin-infinite-objective", Double.PositiveInfinity] do
            generate caseName <| fun context ->
                let initial = context.var.d1("initial", 1)
                let direction = context.var.d1("direction", 1)
                let output = context.var.d1("output", 1)
                initial[0] <== 0.0
                direction[0] <== 1.0
                context.optimization.findmin 1 (initial,direction) (D 1.0)
                    (fun value _ -> value <== nonfinite) output

        for caseName, initialValue, directionValue, stepWidth in
            ["findmin-nan-initial", Double.NaN, 1.0, 1.0;
             "findmin-nan-direction", 0.0, Double.NaN, 1.0;
             "findmin-nan-step", 0.0, 1.0, Double.NaN] do
            generate caseName <| fun context ->
                let initial = context.var.d1("initial", 1)
                let direction = context.var.d1("direction", 1)
                let output = context.var.d1("output", 1)
                initial[0] <== initialValue
                direction[0] <== directionValue
                context.optimization.findmin 0 (initial,direction) (D stepWidth)
                    (fun value _ -> value <== 0.0) output

        generate "findmin-midpoint-large" <| fun context ->
            let initial = context.var.d1("initial", 1)
            let direction = context.var.d1("direction", 1)
            let output = context.var.d1("output", 1)
            initial[0] <== 1e308
            direction[0] <== 1.0
            context.optimization.findmin 0 (initial,direction) (D 1e307)
                (fun value _ -> value <== 0.0) output
            context.print.t (output[0]/1e308)

        generate "findmin-point-overflow" <| fun context ->
            let initial = context.var.d1("initial", 1)
            let direction = context.var.d1("direction", 1)
            let output = context.var.d1("output", 1)
            initial[0] <== 1e308
            direction[0] <== 1.0
            context.optimization.findmin 0 (initial,direction) (D 1e308)
                (fun value _ -> value <== 0.0) output

        generate "normalize-zero" <| fun context ->
            let vector = context.var.d1 "vector"
            vector.allocate 2
            vector.clear()
            context.la.normalize vector

        generate "normalize-complex-zero" <| fun context ->
            let vector = context.var.z1 "vector"
            vector.allocate 2
            vector.clear()
            context.la.normalize vector

        generate "pseudoinverse-zero-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let inverse = context.var.d2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(2, 2)
            matrix.clear()
            context.la.inverse_matrix2(inverse, matrix, double0(Dbl 1e-10))
            context.print.t (inverse[0,0] + inverse[1,1])

        generate "pseudoinverse-zero-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let inverse = context.var.z2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(2, 2)
            matrix.clear()
            context.la.inverse_matrix2(inverse, matrix, double0(Dbl 1e-10))
            context.print.t (inverse[0,0].re + inverse[1,1].re)

        generate "inverse-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let inverse = context.var.d2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 4.0
            context.la.inverse_matrix(inverse,matrix)
            context.print.t (inverse[0,0] + inverse[1,1])

        generate "inverse-alias-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 4.0
            context.la.inverse_matrix(matrix,matrix)
            context.print.t (matrix[0,0] + matrix[1,1])

        generate "inverse-alias-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(4.0, 0.0))
            context.la.inverse_matrix(matrix,matrix)
            context.print.t (matrix[0,0].re + matrix[1,1].re)

        generate "inverse-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let inverse = context.var.z2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(4.0, 0.0))
            context.la.inverse_matrix(inverse,matrix)
            context.print.t (inverse[0,0].re + inverse[1,1].re)

        generate "svd-alias-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let singular = context.var.d1 "singular"
            let vt = context.var.d2 "vt"
            matrix.allocate(2, 2)
            singular.allocate 2
            vt.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 4.0
            context.la.svd matrix (matrix,singular,vt)
            context.print.t singular[0]

        generate "svd-alias-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let singular = context.var.d1 "singular"
            let vt = context.var.z2 "vt"
            matrix.allocate(2, 2)
            singular.allocate 2
            vt.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(4.0, 0.0))
            context.la.svd matrix (matrix,singular,vt)
            context.print.t singular[0]

        generate "svd-alias-vt-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let u = context.var.d2 "u"
            let singular = context.var.d1 "singular"
            matrix.allocate(2, 2)
            u.allocate(2, 2)
            singular.allocate 2
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 4.0
            context.la.svd matrix (u,singular,matrix)
            context.print.t singular[0]

        generate "svd-alias-vt-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let u = context.var.z2 "u"
            let singular = context.var.d1 "singular"
            matrix.allocate(2, 2)
            u.allocate(2, 2)
            singular.allocate 2
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(4.0, 0.0))
            context.la.svd matrix (u,singular,matrix)
            context.print.t singular[0]

        generate "inverse-singular" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let inverse = context.var.d2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(2, 2)
            matrix.clear()
            context.la.inverse_matrix(inverse,matrix)

        generate "inverse-non-square" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let inverse = context.var.d2 "inverse"
            matrix.allocate(2, 3)
            inverse.allocate(2, 2)
            context.la.inverse_matrix(inverse,matrix)

        generate "inverse-small-output" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let inverse = context.var.z2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(1, 1)
            context.la.inverse_matrix(inverse,matrix)

        generate "solve-short-rhs" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let rhs = context.var.d1 "rhs"
            matrix.allocate(2, 2)
            rhs.allocate 1
            context.la.solve_simuleq(matrix,rhs)

        generate "solve-wrong-rhs-rows" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let rhs = context.var.z2 "rhs"
            matrix.allocate(2, 2)
            rhs.allocate(1, 2)
            context.la.solve_simuleqs(matrix,rhs)

        generate "determinant-non-square" <| fun context ->
            let matrix = context.var.d2 "matrix"
            matrix.allocate(2, 3)
            context.la.determinant matrix <| fun result -> context.print.t result

        generate "determinant-complex-non-square" <| fun context ->
            let matrix = context.var.z2 "matrix"
            matrix.allocate(2, 3)
            context.la.determinant matrix <| fun result -> context.print.t result

        generate "determinant-regular-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 5.0
            context.la.determinant matrix <| fun result -> context.print.t result

        generate "determinant-regular-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(5.0, 0.0))
            context.la.determinant matrix <| fun result -> context.print.t result

        generate "determinant-singular-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            context.la.determinant matrix <| fun result -> context.print.t result

        generate "determinant-singular-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            context.la.determinant matrix <| fun result -> context.print.t result

        generate "rank-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let rank = context.var.i0 "rank"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 4.0
            context.la.rank(rank, matrix, double0(Dbl 1e-10))
            context.print.t rank

        generate "rank-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let rank = context.var.d0 "rank"
            matrix.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(4.0, 0.0))
            context.la.rank(rank, matrix, double0(Dbl 1e-10))
            context.print.t rank

        generate "homogeneous-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let solution = context.var.d1 "solution"
            matrix.allocate(2, 2)
            solution.allocate 2
            matrix.clear()
            matrix[0,0] <== 1.0
            context.la.solve_homogeneq(matrix, solution)
            context.print.t (asm.abs solution[1])

        generate "homogeneous-complex-wide" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let solution = context.var.z1 "solution"
            matrix.allocate(2, 3)
            solution.allocate 3
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(1.0, 0.0))
            matrix[1,1] <== complex0(Cpx(1.0, 0.0))
            context.la.solve_homogeneq(matrix, solution)
            context.print.t (asm.abs solution[2])

        generate "homogeneous-short-output" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let solution = context.var.d1 "solution"
            matrix.allocate(2, 2)
            solution.allocate 1
            context.la.solve_homogeneq(matrix, solution)

        generate "pseudoinverse-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let inverse = context.var.d2 "inverse"
            matrix.allocate(2, 3)
            inverse.allocate(3, 2)
            matrix.clear()
            matrix[0,0] <== 1.0
            matrix[1,1] <== 2.0
            context.la.inverse_matrix2(inverse, matrix, double0(Dbl 1e-10))
            context.print.t (inverse[0,0] + inverse[1,1])

        generate "pseudoinverse-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let inverse = context.var.z2 "inverse"
            matrix.allocate(2, 2)
            inverse.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(1.0, 1.0))
            matrix[1,1] <== complex0(Cpx(2.0, 0.0))
            context.la.inverse_matrix2(inverse, matrix, double0(Dbl 1e-10))
            context.print.t inverse[0,0].im

        generate "pseudoinverse-small-output" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let inverse = context.var.d2 "inverse"
            matrix.allocate(2, 3)
            inverse.allocate(1, 1)
            context.la.inverse_matrix2(inverse, matrix, double0(Dbl 1e-10))

        generate "tikhonov-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let rhs = context.var.z1 "rhs"
            matrix.allocate(2, 1)
            rhs.allocate 2
            matrix.clear()
            rhs.clear()
            matrix[0,0] <== complex0(Cpx(1.0, 1.0))
            matrix[1,0] <== complex0(Cpx(1.0, 0.0))
            rhs[0] <== complex0(Cpx(1.0, 0.0))
            context.la.solve_simuleq_t(matrix, rhs) <| fun solution ->
                context.print.t solution[0].re
                context.print.t solution[0].im

        generate "tikhonov-column" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let rhs = context.var.z2 "rhs"
            matrix.allocate(2, 1)
            rhs.allocate(2, 1)
            matrix.clear()
            rhs.clear()
            matrix[0,0] <== complex0(Cpx(1.0, 0.0))
            rhs[0,0] <== complex0(Cpx(1.0, 0.0))
            context.la.solve_simuleq_tt2(matrix, rhs, double0(Dbl 1e-6)) <| fun solution ->
                context.print.t solution[0].re

        generate "tikhonov-short-rhs" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let rhs = context.var.d1 "rhs"
            matrix.allocate(2, 1)
            rhs.allocate 1
            context.la.solve_simuleq_t(matrix, rhs) ignore

        generate "tikhonov-wide-rhs" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let rhs = context.var.z2 "rhs"
            matrix.allocate(2, 1)
            rhs.allocate(2, 2)
            context.la.solve_simuleq_tt2(matrix, rhs, double0(Dbl 1e-6)) ignore

        generate "tikhonov-overflow-real" <| fun context ->
            let matrix = context.var.d2 "matrix"
            let rhs = context.var.d1 "rhs"
            matrix.allocate(1, 1)
            rhs.allocate 1
            matrix[0,0] <== 1e200
            rhs[0] <== 1.0
            context.la.solve_simuleq_tt(matrix, rhs, 1.0) <| fun solution -> context.print.t (solution[0]*D 1e200)

        generate "tikhonov-overflow-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let rhs = context.var.z1 "rhs"
            matrix.allocate(1, 1)
            rhs.allocate 1
            matrix[0,0] <== complex0(Cpx(1e200, 0.0))
            rhs[0] <== complex0(Cpx(1.0, 0.0))
            context.la.solve_simuleq_tt(matrix, rhs, 1.0) <| fun solution -> context.print.t (solution[0].re*D 1e200)

        for complex in [false; true] do
            generate (if complex then "tikhonov-conditioned-complex" else "tikhonov-conditioned-real") <| fun context ->
                if complex then
                    let matrix = context.var.z2("matrix",2,2)
                    let rhs = context.var.z1("rhs",2)
                    matrix.clear()
                    rhs.clear()
                    matrix[0,0] <== 1.0
                    matrix[0,1] <== 1.0
                    matrix[1,1] <== 1e-10
                    rhs[1] <== complex0(Cpx(0.0,1e-10))
                    context.la.solve_simuleq_tt(matrix,rhs,1e-14) <| fun solution ->
                        context.print.t solution[0].im
                        context.print.t solution[1].im
                    context.print.t matrix[1,1].re
                else
                    let matrix = context.var.d2("matrix",2,2)
                    let rhs = context.var.d1("rhs",2)
                    matrix.clear()
                    rhs.clear()
                    matrix[0,0] <== 1.0
                    matrix[0,1] <== 1.0
                    matrix[1,1] <== 1e-10
                    rhs[1] <== 1e-10
                    context.la.solve_simuleq_tt(matrix,rhs,1e-14) <| fun solution ->
                        context.print.t solution[0]
                        context.print.t solution[1]
                    context.print.t matrix[1,1]

        generate "tikhonov-zero-regularization" <| fun context ->
            let matrix = context.var.d2("matrix",1,2)
            let rhs = context.var.d1("rhs",1)
            matrix[0,0] <== 1.0
            matrix[0,1] <== 1.0
            rhs[0] <== 2.0
            context.la.solve_simuleq_tt(matrix,rhs,0.0) <| fun solution ->
                context.print.t (solution[0]+solution[1])
        generate "tikhonov-zero-matrix" <| fun context ->
            let matrix = context.var.z2("matrix",2,1)
            let rhs = context.var.z1("rhs",2)
            matrix.clear()
            rhs.clear()
            context.la.solve_simuleq_tt(matrix,rhs,0.0) <| fun solution ->
                context.print.t (asm.abs solution[0])
        for caseName, value in ["negative",-1.0; "nan",Double.NaN; "infinite",Double.PositiveInfinity] do
            generate ("tikhonov-lambda-"+caseName) <| fun context ->
                let matrix = context.var.d2("matrix",1,1)
                let rhs = context.var.d1("rhs",1)
                let regularization = context.var.d0 "regularization"
                regularization <== value
                context.la.solve_simuleq_tt(matrix,rhs,regularization) ignore

        let generateEigenStandard caseName (rows:int) (columns:int) (valueCount:int) (vectorOrder:int) =
            generate caseName <| fun context ->
                let matrix = context.var.z2 "matrix"
                let values = context.var.z1 "values"
                let vectors = context.var.z2 "vectors"
                matrix.allocate(rows, columns)
                values.allocate valueCount
                vectors.allocate(vectorOrder, vectorOrder)
                matrix.clear()
                matrix[0,0] <== complex0(Cpx(2.0, 0.0))
                matrix[1,1] <== complex0(Cpx(4.0, 0.0))
                context.la.eigen_matrix (values, vectors) matrix
                context.print.t values[0].re

        let generateEigenGeneralized caseName (secondOrder:int) (secondValueCount:int) =
            generate caseName <| fun context ->
                let matrix = context.var.z2 "matrix"
                let second = context.var.z2 "second"
                let alpha = context.var.z1 "alpha"
                let beta = context.var.z1 "beta"
                let vectors = context.var.z2 "vectors"
                matrix.allocate(2, 2)
                second.allocate(secondOrder, secondOrder)
                alpha.allocate 2
                beta.allocate secondValueCount
                vectors.allocate(2, 2)
                matrix.clear()
                second.clear()
                matrix[0,0] <== complex0(Cpx(2.0, 0.0))
                matrix[1,1] <== complex0(Cpx(4.0, 0.0))
                second[0,0] <== complex0(Cpx(1.0, 0.0))
                second[1,1] <== complex0(Cpx(1.0, 0.0))
                context.la.eigen_matrix2 (alpha, beta, vectors) matrix second
                context.print.t (alpha[0].re / beta[0].re)

        generateEigenStandard "eigen-standard" 2 2 2 2
        generateEigenStandard "eigen-standard-non-square" 2 3 2 2
        generateEigenGeneralized "eigen-generalized" 2 2
        generateEigenGeneralized "eigen-generalized-mismatch" 3 2

        if language = C99 || language = Fortran || language = Python then
            generate "fft1-short-output" <| fun context ->
                let input = context.var.z1 "input"
                let output = context.var.z1 "output"
                input.allocate 4
                output.allocate 2
                context.fft1.fft("forwardPlan",input,output)

            generate "fft2-short-output" <| fun context ->
                let input = context.var.z2 "input"
                let output = context.var.z2 "output"
                input.allocate(2, 2)
                output.allocate(2, 1)
                context.fft2.fft("forwardPlan",input,output)

            generate "fft1-empty-input" <| fun context ->
                let input = context.var.z1 "input"
                let output = context.var.z1 "output"
                input.allocate 0
                output.allocate 0
                context.fft1.fft("forwardPlan",input,output)

            generate "ifftshift2-single-row" <| fun context ->
                let matrix = context.var.z2 "matrix"
                matrix.allocate(1, 2)
                matrix[0,0] <== complex0(Cpx(1.0, 0.0))
                matrix[0,1] <== complex0(Cpx(2.0, 0.0))
                fft2.ifftshift2 context matrix
                context.print.t (10.0 * matrix[0,0].re + matrix[0,1].re)

            generate "fft1-roundtrip" <| fun context ->
                let input = context.var.z1 "input"
                let transformed = context.var.z1 "transformed"
                let recovered = context.var.z1 "recovered"
                let forwardValue = context.var.d0 "forwardValue"
                input.allocate 4
                transformed.allocate 4
                recovered.allocate 4
                input.clear()
                input[2] <== complex0(Cpx(4.0, 0.0))
                context.fft1.fft("forwardPlan",input,transformed)
                forwardValue <== transformed[0].re
                context.fft1.ifft("inversePlan",transformed,recovered)
                context.print.t (forwardValue + recovered[2].re)

            generate "fft2-roundtrip" <| fun context ->
                let input = context.var.z2 "input"
                let transformed = context.var.z2 "transformed"
                let recovered = context.var.z2 "recovered"
                let forwardMagnitude = context.var.d0 "forwardMagnitude"
                input.allocate(2, 3)
                transformed.allocate(2, 3)
                recovered.allocate(2, 3)
                input.clear()
                input[1,1] <== complex0(Cpx(6.0, 0.0))
                context.fft2.fft("forwardPlan",input,transformed)
                forwardMagnitude <== asm.abs(transformed[0,0])
                context.fft2.ifft("inversePlan",transformed,recovered)
                context.print.t (forwardMagnitude + recovered[1,1].re)

            generate "fft2-coefficients" <| fun context ->
                let input = context.var.z2 "input"
                let transformed = context.var.z2 "transformed"
                input.allocate(2, 3)
                transformed.allocate(2, 3)
                for i in 0..1 do
                    for j in 0..2 do
                        input[i,j] <== complex0(Cpx(float (1+i*3+j), float (i-j)))
                context.fft2.fft("forwardPlan",input,transformed)
                for i in 0..1 do
                    for j in 0..2 do
                        context.print.t transformed[i,j].re
                        context.print.t transformed[i,j].im

        generateEigenStandard "eigen-standard-short-values" 2 2 1 2
        generateEigenStandard "eigen-standard-small-vectors" 2 2 2 1
        generateEigenGeneralized "eigen-generalized-short-beta" 2 1

        if language = C99 || language = Fortran then
            generateEigenStandard "eigen-standard-info" 2 2 2 2
            generateEigenGeneralized "eigen-generalized-info" 2 2

        let generateSvd caseName (uOrder:int) (singularLength:int) (vtOrder:int) =
            generate caseName <| fun context ->
                let matrix = context.var.d2 "matrix"
                let u = context.var.d2 "u"
                let singular = context.var.d1 "singular"
                let vt = context.var.d2 "vt"
                matrix.allocate(2, 2)
                u.allocate(uOrder, uOrder)
                singular.allocate singularLength
                vt.allocate(vtOrder, vtOrder)
                matrix.clear()
                matrix[0,0] <== 2.0
                matrix[1,1] <== 4.0
                context.la.svd matrix (u, singular, vt)
                context.print.t singular[0]
        generateSvd "svd-real" 2 2 2
        generateSvd "svd-small-u" 1 2 2
        generateSvd "svd-short-singular" 2 1 2
        generateSvd "svd-small-vt" 2 2 1

        generate "svd-complex" <| fun context ->
            let matrix = context.var.z2 "matrix"
            let u = context.var.z2 "u"
            let singular = context.var.d1 "singular"
            let vt = context.var.z2 "vt"
            matrix.allocate(2, 2)
            u.allocate(2, 2)
            singular.allocate 2
            vt.allocate(2, 2)
            matrix.clear()
            matrix[0,0] <== complex0(Cpx(2.0, 0.0))
            matrix[1,1] <== complex0(Cpx(4.0, 0.0))
            context.la.svd matrix (u, singular, vt)
            context.print.t singular[0]

        generate "spline-load" <| fun context ->
            let spline = context.interpolate.splineDouble()
            spline.load "data"
            let result = context.var.d0 "result"
            spline.p result (double0(Dbl 0.5))
            context.print.t result

        generate "persistence-invalid-version" <| fun context ->
            let value = context.var.i0 "value"
            value <== 9
            context.io.load(value,"data.bin")
            context.print.t value

        generate "persistence-array" <| fun context ->
            let value = context.var.i1 "value"
            context.io.load(value,"data.bin")
            context.print.t value[0]

        generate "persistence-empty-array" <| fun context ->
            let value = context.var.i1 "value"
            context.io.load(value,"data.bin")
            context.print.t value.size1

        generate "persistence-tensor" <| fun context ->
            let value = context.var.i3 "value"
            context.io.load(value,"data.bin")
            context.print.t value[0,0,0]

    let private generateWebProductValidation outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "dot-length-mismatch-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let left = context.var.d1 "left"
            let right = context.var.d1 "right"
            let output = context.var.d0 "output"
            left.allocate 2
            right.allocate 1
            context.la.dot(output, left, right)

    let private generateWebArrayValidation outputRoot (directoryName, language) =
        let outputDirectory = Path.Combine(outputRoot, "array-shape-vector-" + directoryName)
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [language] outputDirectory "smoke" "1.0" <| fun context ->
            let target = context.var.i1 "target"
            let source = context.var.i1 "source"
            target.allocate 2
            source.allocate 1
            target <== source

    let private generatePhpInitializedArrays outputRoot =
        let generate caseName code =
            let outputDirectory = Path.Combine(outputRoot, "php-initialized-" + caseName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [PHP] outputDirectory "smoke" "1.0" code

        generate "integer" <| fun context ->
            let values = context.var.ip1("values", [3; 7])
            context.print.t values[1]

        generate "real" <| fun context ->
            let values = context.var.dp1("values", [1.25; 2.5])
            context.print.t values[1]

        generate "duplicate" <| fun context ->
            let values = context.var.ip1("values", [1])
            values[0] <== 5
            let duplicate = context.var.ip1("values", [1])
            context.print.t duplicate[0]

        generate "integer-branch" <| fun context ->
            let flag = context.var.i0 "flag"
            flag <== 0
            context.br.if2 (flag .= 1)
                (fun () -> context.var.ip1("values", [7]) |> ignore)
                (fun () ->
                    let values = context.var.ip1("values", [7])
                    context.print.t values[0])

        generate "real-branch" <| fun context ->
            let flag = context.var.i0 "flag"
            flag <== 0
            context.br.if2 (flag .= 1)
                (fun () -> context.var.dp1("values", [2.5]) |> ignore)
                (fun () ->
                    let values = context.var.dp1("values", [2.5])
                    context.print.t values[0])

    let private generatePhpJsonSchema outputRoot =
        let generate caseName code =
            let outputDirectory = Path.Combine(outputRoot, "php-json-schema-" + caseName)
            Directory.CreateDirectory(outputDirectory) |> ignore
            Compile [PHP] outputDirectory "smoke" "1.0" code

        let schema (context:Aqualis) =
            JsonSchema.obj [
                "Identity", JsonSchema.sameAs (context.php.var "expected") (JsonSchema.anyOf [JsonSchema.string; JsonSchema.int])
                "Items", JsonSchema.list (JsonSchema.obj ["Value", JsonSchema.string])
                "Nested", JsonSchema.list (JsonSchema.list JsonSchema.int)
                "EmptyObject", JsonSchema.obj []
                "Map", JsonSchema.mapExactly ["k"] JsonSchema.string
            ]

        let policy =
            { JsonFailurePolicy.defaults with
                ReadPublicMessage = "read-error"
                SchemaPublicMessage = "schema-error"
                UpdatePublicMessage = "update-error" }

        generate "read" <| fun context ->
            context.php.var "expected" <== 7
            let path = PHPdata.f("$argv[1]",context)
            JsonData.read context (PhpVariableName.create "jsonRead") path (schema context) policy |> ignore
            context.php.echo "ok"

        generate "read-expression" <| fun context ->
            context.php.phpcode <| fun () -> context.writein "$expectedA = false; $expectedB = true;"
            let expected = PHPdata.f("$expectedA || $expectedB",context)
            JsonData.read context (PhpVariableName.create "expressionRead")
                (PHPdata.f("$argv[1]",context)) (JsonSchema.sameAs expected JsonSchema.bool) policy
            |> ignore
            context.php.echo "ok"

        generate "read-path" <| fun context ->
            context.php.phpcode <| fun () ->
                context.writein "$calls = 0; function nextPath() { global $argv, $calls; $calls++; return $calls === 1 ? $argv[1] : 'missing.json'; }"
            context.php.tryReadJsonFile(
                PhpVariableName.create "pathRead",
                PHPdata.f("nextPath()",context),
                JsonReadOptions.defaults)
            |> ignore
            context.php.echo (PHPdata.f("($pathRead['success'] ? 'ok' : $pathRead['error']).':'.$calls",context))

        generate "update" <| fun context ->
            context.php.var "expected" <== 7
            let path = PHPdata.f("$argv[1]",context)
            JsonData.updateAtomic context (PhpVariableName.create "jsonUpdate") path (schema context) policy
                (fun latest -> latest["Items"].[0].["Value"] <== "b")
            |> ignore
            context.php.echo "ok"

        generate "update-object-to-list" <| fun context ->
            let schema = JsonSchema.obj ["Payload", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
            JsonData.updateAtomic context (PhpVariableName.create "shapeUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"] <== PHPdata.f("[1, 2]",context))
            |> ignore
            context.php.echo "ok"

        generate "update-object-to-empty-list" <| fun context ->
            let schema = JsonSchema.obj ["Payload", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
            JsonData.updateAtomic context (PhpVariableName.create "emptyShapeUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"] <== PHPdata.f("[]",context))
            |> ignore
            context.php.echo "ok"

        generate "update-numeric-object-to-list" <| fun context ->
            let schema = JsonSchema.obj ["Payload", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
            JsonData.updateAtomic context (PhpVariableName.create "numericShapeUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"] <== PHPdata.f("[1, 2]",context))
            |> ignore
            context.php.echo "ok"

        generate "update-numeric-object-unchanged" <| fun context ->
            let schema = JsonSchema.obj ["Payload", JsonSchema.obj []]
            JsonData.updateAtomic context (PhpVariableName.create "numericNoopUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy ignore
            |> ignore
            context.php.echo "ok"

        generate "update-side-effect-key" <| fun context ->
            context.php.phpcode <| fun () ->
                context.writein "$keyCalls = 0; function nextPayloadKey() { global $keyCalls; $keyCalls++; return 'Payload'; }"
            let schema = JsonSchema.obj ["Payload", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
            JsonData.updateAtomic context (PhpVariableName.create "dynamicShapeUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest[PHPdata.f("nextPayloadKey()",context)] <== PHPdata.f("[]",context))
            |> ignore
            context.php.echo (PHPdata.f("(string)$keyCalls",context))

        generate "update-nested-numeric-key" <| fun context ->
            let schema =
                JsonSchema.obj [
                    "Payload", JsonSchema.obj ["0", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
                ]
            JsonData.updateAtomic context (PhpVariableName.create "nestedNumericUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"].["0"] <== PHPdata.f("[]",context))
            |> ignore
            context.php.echo "ok"

        generate "update-object-self-assignment" <| fun context ->
            let schema = JsonSchema.obj ["Payload", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
            JsonData.updateAtomic context (PhpVariableName.create "selfUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"] <== latest["Payload"])
            |> ignore
            context.php.echo "ok"

        generate "update-nested-self-assignment" <| fun context ->
            let schema =
                JsonSchema.obj ["Payload", JsonSchema.obj ["Nested", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]]
            JsonData.updateAtomic context (PhpVariableName.create "nestedSelfUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"] <== latest["Payload"])
            |> ignore
            context.php.echo "ok"

        generate "update-parent-copy" <| fun context ->
            let schema =
                JsonSchema.obj ["Payload", JsonSchema.obj ["Nested", JsonSchema.obj []]]
            JsonData.updateAtomic context (PhpVariableName.create "parentCopyUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest ->
                    let nested = latest["Payload"].["Nested"]
                    latest["Payload"] <== PHPdata.f("['Nested' => " + nested.code + "]",context))
            |> ignore
            context.php.echo "ok"

        generate "update-list-to-object" <| fun context ->
            let schema = JsonSchema.obj ["Payload", JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]]
            JsonData.updateAtomic context (PhpVariableName.create "objectShapeUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest["Payload"] <== PHPdata.f("(object)[]",context))
            |> ignore
            context.php.echo "ok"

        generate "update-side-effect-copy" <| fun context ->
            context.php.phpcode <| fun () ->
                context.writein "$keyCalls = 0; function nextCopyKey() { global $keyCalls; $keyCalls++; return $keyCalls === 1 ? 'Source' : 'Target'; }"
            let field = JsonSchema.anyOf [JsonSchema.obj []; JsonSchema.list JsonSchema.int]
            let schema = JsonSchema.obj ["Source", field; "Target", field]
            JsonData.updateAtomic context (PhpVariableName.create "dynamicCopyUpdate")
                (PHPdata.f("$argv[1]",context)) schema policy
                (fun latest -> latest[PHPdata.f("nextCopyKey()",context)] <== latest[PHPdata.f("nextCopyKey()",context)])
            |> ignore
            context.php.echo (PHPdata.f("(string)$keyCalls",context))

        generate "read-rule-order" <| fun context ->
            let schema =
                JsonSchema.andAlso [
                    JsonRule.sameLength "A" "B"
                    JsonRule.uniqueFieldInList "Entries" "ID"
                    JsonSchema.obj [
                        "A", JsonSchema.list JsonSchema.int
                        "B", JsonSchema.list JsonSchema.int
                        "Entries", JsonSchema.list (JsonSchema.obj ["ID", JsonSchema.string])
                    ]
                ]
            JsonData.read context (PhpVariableName.create "orderedRead")
                (PHPdata.f("$argv[1]",context)) schema policy
            |> ignore
            context.php.echo "ok"

    let private generatePhpLoopExit outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "php-loop-exit")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [PHP] outputDirectory "smoke" "1.0" <| fun context ->
            expr.loopPh context <| fun (exitLoop,_) -> exitLoop()
            context.php.echo "ok"

    let private generateFortranIntegerAbsBoundary outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "fortran-integer-abs-boundary")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [Fortran] outputDirectory "smoke" "1.0" <| fun context ->
            let value = context.var.i0 "value"
            value <== Int32.MinValue
            context.print.t (asm.abs value)

    let private generatePythonFunctionArrayResults outputRoot =
        let outputDirectory = Path.Combine(outputRoot, "python-function-array-results")
        Directory.CreateDirectory(outputDirectory) |> ignore
        Compile [Python] outputDirectory "smoke" "1" (fun c ->
            let matrix = c.var.z2("matrix", 2, 2)
            matrix.clear()
            matrix[0,0] <== 2.0
            matrix[1,1] <== 4.0
            let rhs = c.var.z1("rhs", 2)
            rhs[0] <== 4.0
            rhs[1] <== 12.0
            let inverse = c.var.z2("inverse", 2, 2)
            let u = c.var.z2("u", 2, 2)
            let singular = c.var.d1("singular", 2)
            let vt = c.var.z2("vt", 2, 2)
            let eigenvalues = c.var.z1("eigenvalues", 2)
            let denominators = c.var.z1("denominators", 2)
            let vectors = c.var.z2("vectors", 2, 2)
            c.func "solve_system" (fun child ->
                matrix.farg child (fun a -> rhs.farg child (fun b -> child.la.solve_simuleq(a,b))))
            c.func "invert_matrix" (fun child ->
                matrix.farg child (fun a -> inverse.farg child (fun b -> child.la.inverse_matrix(b,a))))
            c.func "decompose_matrix" (fun child ->
                matrix.farg child (fun a -> u.farg child (fun fu -> singular.farg child (fun fs -> vt.farg child (fun fv ->
                    child.la.svd a (fu,fs,fv))))))
            c.func "find_eigenvectors" (fun child ->
                matrix.farg child (fun a -> eigenvalues.farg child (fun w -> vectors.farg child (fun v ->
                    child.la.eigen_matrix (w,v) a))))
            c.writein "assert numpy.allclose(rhs, [2, 3])"
            c.writein "assert numpy.allclose(matrix @ inverse, numpy.eye(2))"
            c.writein "assert numpy.allclose(u @ numpy.diag(singular) @ vt, matrix)"
            c.writein "assert numpy.allclose(numpy.sort(eigenvalues), [2, 4])"
            c.writein "assert numpy.allclose(matrix @ vectors, vectors * eigenvalues)"
            c.func "find_generalized_eigenvectors" (fun child ->
                matrix.farg child (fun a -> eigenvalues.farg child (fun w -> denominators.farg child (fun d -> vectors.farg child (fun v ->
                    child.la.eigen_matrix2 (w,d,v) a a)))))
            c.writein "assert numpy.allclose(eigenvalues / denominators, [1, 1])"
            c.writein "assert numpy.allclose(numpy.linalg.norm(vectors, axis=0), [1, 1])"
            let realMatrix = c.var.d2("realMatrix", 2, 2)
            realMatrix.clear()
            realMatrix[0,0] <== 2.0
            realMatrix[1,1] <== 4.0
            let realRhs = c.var.d1("realRhs", 2)
            realRhs[0] <== 4.0
            realRhs[1] <== 12.0
            c.func "solve_real_system" (fun child ->
                realMatrix.farg child (fun a -> realRhs.farg child (fun b -> child.la.solve_simuleq(a,b))))
            c.writein "assert numpy.allclose(realRhs, [2, 3])")

    let private generateTridiagonalSplines outputRoot (directoryName, language) =
        let generate name body =
            let directory = Path.Combine(outputRoot,name+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1.0" body
        generate "spline-tridiagonal-real" <| fun context ->
            let spline = context.interpolate.splineDouble()
            spline.X.allocate 4
            spline.Y.allocate 4
            for i, x, y in [0,0.0,0.0; 1,0.5,1.0; 2,2.0,-1.0; 3,4.0,2.0] do
                spline.X[i] <== x
                spline.Y[i] <== y
            spline.set()
            let result = context.var.d0 "result"
            for query in [0.0;0.25;0.5;1.0;2.0;3.0;4.0] do
                spline.p result (D query)
                context.print.t result
                spline.dp result (D query)
                context.print.t result
            spline.save "spline"
        generate "spline-tridiagonal-complex" <| fun context ->
            let spline = context.interpolate.splineComplex(true)
            spline.X.allocate 4
            spline.Y.allocate 4
            for i, x, re, im in [0,0.0,0.0,2.0; 1,0.5,1.0,-1.0; 2,2.0,-1.0,3.0; 3,4.0,2.0,0.0] do
                spline.X[i] <== x
                spline.Y[i] <== complex0(Cpx(re,im))
            spline.set()
            let result = context.var.z0 "result"
            for query in [0.0;0.25;0.5;1.0;2.0;3.0;4.0] do
                spline.p result (D query)
                context.print.t result.re
                context.print.t result.im
                spline.dp result (D query)
                context.print.t result.re
                context.print.t result.im
            spline.save "spline"
        generate "spline-tridiagonal-large" <| fun context ->
            let spline = context.interpolate.splineDouble()
            spline.X.allocate 10000
            spline.Y.allocate 10000
            context.iter.num 10000 <| fun i ->
                spline.X[i] <== i
                spline.Y[i] <== 2*i+1
            spline.set()
            let result = context.var.d0 "result"
            spline.p result (D 5000.25)
            context.print.t result
            spline.dp result (D 5000.25)
            context.print.t result

    let private generatePhpRandom outputRoot =
        let directory = Path.Combine(outputRoot, "php-random")
        Directory.CreateDirectory(directory) |> ignore
        Compile [PHP] directory "smoke" "1.0" <| fun c ->
            let sample = c.var.d0 "sample"
            c.asm.random <| fun (_, getRandom) ->
                getRandom sample
                c.php.phpcode <| fun () ->
                    c.writein "if (!isset($sample) || !is_finite($sample) || $sample < 0 || $sample > 1) { throw new RuntimeException('Invalid uniform sample'); }"
            c.asm.random_normaldistribution <| fun (_, getNormal) ->
                getNormal (D 3.0, D 2.0, sample)
                c.php.phpcode <| fun () ->
                    c.writein "if (!is_finite($sample)) { throw new RuntimeException('Invalid normal sample'); }"
            c.php.echo "ok"

    let private generateLetDerivatives outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-derivatives-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun context ->
            let x = context.var.d0 "query"
            x <== 3.0
            let square = context.ch.xLet x (fun v -> v*v)
            let nested = context.ch.xLet (x*x) (fun v -> context.ch.xLet v (fun w -> w*w))
            let mixed = context.ch.xLet x (fun v -> x*v)
            for expression in [square;nested;mixed] do
                let first = asm.diff(expression,x)
                let second = asm.diff(first,x)
                let third = asm.diff(second,x)
                context.print.t expression
                context.print.t first
                context.print.t second
                context.print.t third

    let private generateScaledTikhonov outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-svd-scaling-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun context ->
            for rows, a, b, lambda, normalization in
                [1,1e-310,1e-310,0.0,1.0
                 2,1.0,1.7e308,0.0,1.7e308
                 1,1e-300,1e308,1e100,1e-192
                 1,1e-308,1e308,1e10,1e-20
                 1,1e-310,0.0,1.0,1.0
                 1,1e200,1.0,1.0,1e-200] do
                context.ch.d2 (I rows,I 1) <| fun matrix ->
                context.ch.d1 (I rows) <| fun rhs ->
                    context.iter.num rows <| fun i ->
                        matrix[i,0] <== a
                        rhs[i] <== b
                    context.la.solve_simuleq_tt(matrix,rhs,lambda) <| fun solution ->
                        context.print.t (solution[0]/D normalization)
                context.ch.z2 (I rows,I 1) <| fun matrix ->
                context.ch.z1 (I rows) <| fun rhs ->
                    context.iter.num rows <| fun i ->
                        matrix[i,0] <== a
                        rhs[i] <== complex0(Cpx(b,b))
                    context.la.solve_simuleq_tt(matrix,rhs,lambda) <| fun solution ->
                        context.print.t (solution[0].re/D normalization)
                        context.print.t (solution[0].im/D normalization)

    let private generateLinearAliasing outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-linear-alias-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun context ->
            let real = context.interpolate.linearDouble("realSample",[0.0;1.0;2.0],[0.0;2.0;4.0])
            let complex = context.interpolate.linearComplex("complexSample",[0.0;1.0;2.0],[(0.0,0.0);(2.0,1.0);(4.0,2.0)])
            let query = context.var.d0 "query"
            let calls = context.var.i0 "calls"
            for value in [0.5;1.0;2.0] do
                query <== value
                calls <== 0
                real.y query (fun result -> query <== result; calls <== calls+1)
                context.print.t query
                context.print.t calls
                query <== value
                calls <== 0
                complex.y query (fun result -> query <== result.re; calls <== calls+1)
                context.print.t query
                context.print.t calls

    let private generateSplineAliasing outputRoot (directoryName, language) =
        for complex in [false;true] do
            let name = if complex then "complex" else "real"
            let directory = Path.Combine(outputRoot,"review-spline-alias-"+name+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1" <| fun context ->
                if complex then
                    let spline = context.interpolate.splineComplex(true)
                    spline.X.allocate 3
                    spline.Y.allocate 3
                    for i, x, re, im in [0,0.0,0.0,0.0;1,1.0,1.0,2.0;2,2.0,0.0,0.0] do
                        spline.X[i] <== x
                        spline.Y[i] <== complex0(Cpx(re,im))
                    spline.set()
                    let value = context.var.z0 "value"
                    for query in [0.0;0.5;1.0;1.5;2.0] do
                        value <== complex0(Cpx(query,99.0))
                        spline.p value value.re
                        context.print.t value.re
                        context.print.t value.im
                        value <== complex0(Cpx(query,99.0))
                        spline.dp value value.re
                        context.print.t value.re
                        context.print.t value.im
                else
                    let spline = context.interpolate.splineDouble()
                    spline.X.allocate 3
                    spline.Y.allocate 3
                    for i, x, y in [0,0.0,0.0;1,1.0,1.0;2,2.0,0.0] do
                        spline.X[i] <== x
                        spline.Y[i] <== y
                    spline.set()
                    let value = context.var.d0 "value"
                    for query in [0.0;0.5;1.0;1.5;2.0] do
                        value <== query
                        spline.p value value
                        context.print.t value
                        value <== query
                        spline.dp value value
                        context.print.t value

    let private generateReducedSvd outputRoot (directoryName, language) =
        let generate name body =
            let directory = Path.Combine(outputRoot,"review-"+name+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1" body
        generate "reduced-svd" <| fun context ->
            for rows, columns in [3,2;2,3;2,2;1,3;3,1] do
                let k = min rows columns
                for alias in [false;true] do
                    context.ch.d2 (I rows,I columns) <| fun matrix ->
                    context.ch.d2 (I rows,I columns) <| fun original ->
                    context.ch.d2 (I rows,I k) <| fun u ->
                    context.ch.d2 (I k,I columns) <| fun vt ->
                    context.ch.d1 (I k) <| fun singular ->
                        for i in 0..rows-1 do
                            for j in 0..columns-1 do matrix[i,j] <== double(1+i+2*j)
                        original <== matrix
                        let u = if alias && rows >= columns then matrix else u
                        let vt = if alias && rows < columns then matrix else vt
                        context.la.svdReduced matrix (u,singular,vt)
                        context.ch.dd <| fun (error,value) ->
                            error.clear()
                            original.foreach <| fun (i,j) ->
                                value.clear()
                                context.iter.num k <| fun n -> value <== value+u[i,n]*singular[n]*vt[n,j]
                                error <== error+asm.abs(value-original[i,j])
                            context.print.t error
                    context.ch.z2 (I rows,I columns) <| fun matrix ->
                    context.ch.z2 (I rows,I columns) <| fun original ->
                    context.ch.z2 (I rows,I k) <| fun u ->
                    context.ch.z2 (I k,I columns) <| fun vt ->
                    context.ch.d1 (I k) <| fun singular ->
                        for i in 0..rows-1 do
                            for j in 0..columns-1 do matrix[i,j] <== complex0(Cpx(double(1+i+2*j),double(i-j)))
                        original <== matrix
                        let u = if alias && rows >= columns then matrix else u
                        let vt = if alias && rows < columns then matrix else vt
                        context.la.svdReduced matrix (u,singular,vt)
                        context.ch.d <| fun error ->
                        context.ch.z <| fun value ->
                            error.clear()
                            original.foreach <| fun (i,j) ->
                                value.clear()
                                context.iter.num k <| fun n -> value <== value+u[i,n]*singular[n]*vt[n,j]
                                error <== error+asm.abs(value-original[i,j])
                            context.print.t error
        generate "economy" <| fun context ->
            for rows,columns in [100000,10;10,100000] do
                context.ch.d2 (I rows,I columns) <| fun matrix ->
                context.ch.d1 (I rows) <| fun rhs ->
                    matrix.clear()
                    rhs.clear()
                    context.iter.num 10 <| fun i -> matrix[i,i] <== 1.0; rhs[i] <== 1.0
                    context.la.solve_simuleq_tt(matrix,rhs,0.0) <| fun solution ->
                        context.print.t solution[0]
                        context.print.t solution[9]
                        context.print.t solution[columns-1]
                context.ch.z2 (I rows,I columns) <| fun matrix ->
                context.ch.z1 (I rows) <| fun rhs ->
                    matrix.clear()
                    rhs.clear()
                    context.iter.num 10 <| fun i -> matrix[i,i] <== 1.0; rhs[i] <== complex0(Cpx(1.0,1.0))
                    context.la.solve_simuleq_tt(matrix,rhs,0.0) <| fun solution ->
                        context.print.t solution[0].re
                        context.print.t solution[9].im
                        context.print.t solution[columns-1].re

    let private generateRhsRange outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-rhs-range-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun context ->
            for large,small in [1e200,1e-200;1e300,1e-300] do
                for flip in [false;true] do
                    let big = if flip then 1 else 0
                    let tiny = 1-big
                    context.ch.d2 (I 2,I 2) <| fun matrix ->
                    context.ch.d1 (I 2) <| fun rhs ->
                        matrix.clear()
                        matrix[big,big] <== 1.0
                        matrix[tiny,tiny] <== small
                        rhs[big] <== large
                        rhs[tiny] <== small
                        context.la.solve_simuleq_tt(matrix,rhs,small) <| fun result ->
                            context.print.t (result[big]/D large)
                            context.print.t result[tiny]
                    context.ch.z2 (I 2,I 2) <| fun matrix ->
                    context.ch.z1 (I 2) <| fun rhs ->
                        matrix.clear()
                        matrix[big,big] <== 1.0
                        matrix[tiny,tiny] <== complex0(Cpx(0.0,small))
                        rhs[big] <== complex0(Cpx(large,-large))
                        rhs[tiny] <== complex0(Cpx(-small,small))
                        context.la.solve_simuleq_tt(matrix,rhs,small) <| fun result ->
                            context.print.t (result[big].re/D large)
                            context.print.t (result[big].im/D large)
                            context.print.t result[tiny].re
                            context.print.t result[tiny].im
            context.ch.d2 (I 2,I 2) <| fun matrix ->
            context.ch.d1 (I 2) <| fun rhs ->
                matrix[0,0] <== 1.05
                matrix[1,1] <== 1.05
                matrix[0,1] <== -0.05
                matrix[1,0] <== -0.05
                rhs[0] <== 1.7e308
                rhs[1] <== 1.7e308
                context.la.solve_simuleq_tt(matrix,rhs,0.0) <| fun result ->
                    context.print.t (result[0]/D 1.7e308)
                    context.print.t (result[1]/D 1.7e308)

    let private generateSplineInstances outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-spline-instances-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun context ->
            // These ordinary user variables must not alias spline storage either.
            let user = context.var.d1 "x"
            user.allocate 1
            user[0] <== 99.0
            let first = context.interpolate.splineDouble()
            let second = context.interpolate.splineDouble()
            let complex = context.interpolate.splineComplex(true)
            for spline,height in [first,10.0;second,20.0] do
                spline.X.allocate 2
                spline.Y.allocate 2
                spline.X[0] <== 0.0
                spline.X[1] <== 1.0
                spline.Y[0] <== 0.0
                spline.Y[1] <== height
                spline.set()
            complex.X.allocate 2
            complex.Y.allocate 2
            complex.X[0] <== 0.0
            complex.X[1] <== 1.0
            complex.Y[0] <== 0.0
            complex.Y[1] <== complex0(Cpx(30.0,40.0))
            complex.set()
            let result = context.var.d0 "result"
            let z = context.var.z0 "z"
            for query in [0.25;0.5;0.75] do
                first.p result (D query)
                context.print.t result
                second.p result (D query)
                context.print.t result
                complex.p z (D query)
                context.print.t z.re
                context.print.t z.im
            context.print.t user[0]

    let private generateSplineReset outputRoot (directoryName, language) =
        for isComplex in [false;true] do
            let kind = if isComplex then "complex" else "real"
            let directory = Path.Combine(outputRoot,"review-spline-reset-"+kind+"-"+directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1" <| fun context ->
                if isComplex then
                    let spline = context.interpolate.splineComplex(true)
                    let result = context.var.z0 "result"
                    spline.X.allocate 2
                    spline.Y.allocate 2
                    spline.X[0] <== 0.0
                    spline.X[1] <== 1.0
                    spline.Y[0] <== 0.0
                    context.iter.num 3 <| fun i ->
                        spline.Y[1] <== complex0(Cpx(10.0,20.0))*(i+1)
                        spline.set()
                        spline.p result (D 0.5)
                        context.print.t result.re
                        context.print.t result.im
                    spline.X.deallocate()
                    spline.Y.deallocate()
                    spline.X.allocate 3
                    spline.Y.allocate 3
                    for i,y in [0,0.0;1,1.0;2,0.0] do
                        spline.X[i] <== i
                        spline.Y[i] <== complex0(Cpx(y,2.0*y))
                    spline.set()
                    spline.p result (D 0.5)
                    context.print.t result.re
                    context.print.t result.im
                    spline.save "saved"
                    spline.Y[1] <== 99.0
                    spline.set()
                    spline.load "saved"
                    spline.load "saved"
                    spline.p result (D 0.5)
                    context.print.t result.re
                    context.print.t result.im
                else
                    let spline = context.interpolate.splineDouble()
                    let result = context.var.d0 "result"
                    spline.X.allocate 2
                    spline.Y.allocate 2
                    spline.X[0] <== 0.0
                    spline.X[1] <== 1.0
                    spline.Y[0] <== 0.0
                    context.iter.num 3 <| fun i ->
                        spline.Y[1] <== 10*(i+1)
                        spline.set()
                        spline.p result (D 0.5)
                        context.print.t result
                    spline.X.deallocate()
                    spline.Y.deallocate()
                    spline.X.allocate 3
                    spline.Y.allocate 3
                    for i,y in [0,0.0;1,1.0;2,0.0] do
                        spline.X[i] <== i
                        spline.Y[i] <== y
                    spline.set()
                    spline.p result (D 0.5)
                    context.print.t result
                    spline.save "saved"
                    spline.Y[1] <== 99.0
                    spline.set()
                    spline.load "saved"
                    spline.load "saved"
                    spline.p result (D 0.5)
                    context.print.t result

    let private generateIntrinsicNames outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-intrinsic-names-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun context ->
            let scale = context.var.d0 "scale"
            let fraction = context.var.d0 "fraction"
            let exponent = context.var.d0 "exponent"
            scale <== 1.0
            fraction <== 2.0
            exponent <== 3.0
            let matrix = context.var.d2("matrix",1,1)
            let rhs = context.var.d1("rhs",1)
            matrix[0,0] <== 1.0
            rhs[0] <== fraction
            context.la.solve_simuleq_tt(matrix,rhs,scale) <| fun result -> context.print.t result[0]
            context.print.t scale
            context.print.t fraction
            context.print.t exponent
            context.func "perform_solve" <| fun child ->
                matrix.farg child <| fun a ->
                rhs.farg child <| fun b ->
                    let scale = child.var.d0 "scale"
                    let fraction = child.var.d0 "fraction"
                    let exponent = child.var.d0 "exponent"
                    scale <== 1.0
                    fraction <== 2.0
                    exponent <== 3.0
                    b[0] <== fraction
                    child.la.solve_simuleq_tt(a,b,scale) <| fun result -> b[0] <== result[0]
            context.print.t rhs[0]
            let allocated = context.var.d0 "allocated"
            allocated <== 4.0
            let spline = context.interpolate.splineDouble()
            spline.X.allocate 2
            spline.Y.allocate 2
            spline.X[0] <== 0.0
            spline.X[1] <== 1.0
            spline.Y[0] <== 0.0
            spline.Y[1] <== 10.0
            spline.set()
            spline.set()
            spline.p scale (D 0.5)
            context.print.t scale
            context.print.t allocated

    let private generateEarlyCleanup outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-early-cleanup-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun c ->
            c.iter.num_exit (I 1) (fun (exit,_) -> c.ch.d1 1 (fun values -> values[0] <== 1.0; exit()))
            c.ch.d1 1 (fun values -> values[0] <== 42.0; c.print.t values[0])
            c.ch.d1 1 <| fun outer ->
                outer[0] <== 7.0
                c.iter.num_exit (I 1) (fun (exit,_) -> c.ch.d1 1 (fun _ -> exit()))
                c.print.t outer[0]
            c.iter.loop <| fun (exitOuter,_) ->
                c.ch.i2 (1,1) <| fun outer ->
                    outer[0,0] <== 1
                    c.iter.num_exit (I 1) <| fun (_,_) -> c.ch.z3 (1,1,1) (fun _ -> exitOuter())
            c.ch.i2 (1,1) <| fun values ->
                c.ch.z3 (1,1,1) <| fun other ->
                    values[0,0] <== 42
                    other[0,0,0] <== 0.0
                    c.print.t values[0,0]
            let count = c.var.i0 "count"
            count <== 0
            c.iter.num_exit (I 3) <| fun (exit,i) ->
                c.ch.d1 1 <| fun _ ->
                    count <== count+1
                    c.br.if1 (i .= 1) exit
            c.print.t count
            c.iter.num_exit (I 1) <| fun (exit,_) ->
                c.io.fileOutput "exit.txt" (fun writer -> writer.t (I 7); exit())
            let result = c.var.i0 "result"
            c.io.fileInput "exit.txt" (fun reader -> reader.t result)
            c.print.t result

    let private generateExitScopes outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-exit-scopes-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun c ->
            if language = JavaScript then c.writein "globalThis.print = console.log;"
            c.ch.d1 1 <| fun outer ->
                outer[0] <== 7.0
                c.iter.num_exit (I 1) <| fun (exit,_) -> c.ch.d1 1 (fun _ -> exit())
                c.print.t outer[0]
                if language = PHP then c.php.echo "\n"
            let count = c.var.i0 "count"
            count <== 0
            c.iter.loop <| fun (exitOuter,_) ->
                count <== count+1
                c.iter.num 3 <| fun _ -> c.ch.d1 1 (fun _ -> exitOuter())
                c.br.if1 (count .>= 3) exitOuter
            c.print.t count
            if language = PHP then c.php.echo "\n"
            c.ch.d1 1 (fun values -> values[0] <== 42.0; c.print.t values[0])
            if language = PHP then c.php.echo "\n"

    let private generateSplineFunctionLifetime outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot,"review-spline-function-"+directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1" <| fun c ->
            for manual in [false;true] do
                c.iter.num 3 <| fun _ ->
                    c.func (if manual then "evaluate_manual" else "evaluate_auto") <| fun child ->
                        let spline = child.interpolate.splineDouble()
                        spline.X.allocate 2
                        spline.Y.allocate 2
                        spline.X[0] <== 0.0
                        spline.X[1] <== 1.0
                        spline.Y[0] <== 0.0
                        spline.Y[1] <== 10.0
                        spline.set()
                        let result = child.var.d0 "result"
                        spline.p result (D 0.5)
                        child.print.t result
                        if manual then
                            spline.X.deallocate()
                            spline.Y.deallocate()
            c.iter.range(0,1) <| fun flag ->
                c.func "evaluate_conditional" <| fun child ->
                    flag.farg child <| fun enabled ->
                        child.br.if1 (enabled .> 0) <| fun () ->
                            let spline = child.interpolate.splineComplex(true)
                            spline.X.allocate 2
                            spline.Y.allocate 2
                            spline.X[0] <== 0.0
                            spline.X[1] <== 1.0
                            spline.Y[0] <== 0.0
                            spline.Y[1] <== complex0(Cpx(10.0,20.0))
                            spline.set()
                            let result = child.var.z0 "result"
                            spline.p result (D 0.5)
                            child.print.t result.re

    let private generateHankelScalar outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot, "special-hankel-scalar-" + directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1.0" <| fun c ->
            if language = C99 then c.Setting.DebugMode ON
            let order = c.var.i0 "order"
            let argument = c.var.d0 "argument"
            let result = c.var.z0 "result"
            let printResult () =
                c.print.t result.re
                c.print.t result.im
            c.iter.range(0, 5) <| fun n ->
                order <== n
                for x in [0.5; 1.0; 2.5; -1.25] do
                    argument <== x
                    c.math.hn result (order, argument)
                    printResult()
                c.math.hnfunc order <| fun evaluate ->
                    for x in [0.5; 1.0; 2.5; -1.25] do
                        argument <== x
                        evaluate(result, argument)
                        printResult()

    let private generateHankelArray outputRoot (directoryName, language) =
        let directory = Path.Combine(outputRoot, "special-hankel-array-" + directoryName)
        Directory.CreateDirectory(directory) |> ignore
        Compile [language] directory "smoke" "1.0" <| fun c ->
            if language = C99 then c.Setting.DebugMode ON
            let arguments = c.var.d1("arguments", 4)
            let results = c.var.z1("results", 4)
            for i, x in List.indexed [0.5; 1.0; 2.5; -1.25] do
                arguments[i] <== x
            c.iter.range(0, 5) <| fun order ->
                // hnarray callbacks intentionally retain their one-based API.
                c.math.hnarray (fun i -> results[i-1]) (I 4) (order, fun i -> arguments[i-1])
                c.iter.num 4 <| fun i ->
                    c.print.t results[i].re
                    c.print.t results[i].im

    let private generateLegendreArray outputRoot (directoryName, language) =
        let generate caseName code =
            let directory = Path.Combine(outputRoot, "special-" + caseName + "-" + directoryName)
            Directory.CreateDirectory(directory) |> ignore
            Compile [language] directory "smoke" "1.0" code
        generate "legendre" <| fun c ->
            if language = C99 then c.Setting.DebugMode ON
            let values = c.var.d1("values", 7)
            let argument = c.var.d0 "argument"
            c.iter.range(0, 5) <| fun degree ->
                for x in [-0.75; 0.0; 0.25; 1.0] do
                    argument <== x
                    values <== -999.0
                    c.math.plgndrarray values (degree, argument)
                    c.iter.num (degree+1) <| fun i -> c.print.t values[i]
                    // The caller may supply more storage than the method needs.
                    c.print.t values[6]
        for name, degree, length in ["negative", -1, 1; "short", 1, 1; "empty", 0, 0] do
            generate ("legendre-" + name) <| fun c ->
                let order = c.var.i0 "order"
                let extent = c.var.i0 "extent"
                order <== degree
                extent <== length
                let values = c.var.d1 "values"
                values.allocate extent
                c.math.plgndrarray values (order, D 0.25)
                c.print.s "UNEXPECTED SUCCESS"

    [<EntryPoint>]
    let main arguments =
        match arguments with
        |[| outputRoot; "special-functions" |] ->
            let outputRoot = Path.GetFullPath(outputRoot)
            Directory.CreateDirectory(outputRoot) |> ignore
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateHankelScalar outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateHankelArray outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateLegendreArray outputRoot)
            0
        |[| outputRoot |] ->
            let outputRoot = Path.GetFullPath(outputRoot)
            Directory.CreateDirectory(outputRoot) |> ignore
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateHankelScalar outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateHankelArray outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateLegendreArray outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateLetDerivatives outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateScaledTikhonov outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateLinearAliasing outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateSplineAliasing outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateReducedSvd outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateRhsRange outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateSplineInstances outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateSplineReset outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateIntrinsicNames outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateEarlyCleanup outputRoot)
            generationTargets |> List.iter (generateExitScopes outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python] |> List.iter (generateSplineFunctionLifetime outputRoot)
            generationTargets |> List.iter (generate outputRoot)
            generationTargets |> List.iter (generateLogicalRegressionCases outputRoot)
            generationTargets |> List.iter (generateFrozenLoopBounds outputRoot)
            generationTargets |> List.iter (generateIntegerDivisionBoundaries outputRoot)
            generationTargets |> List.iter (generateArithmeticRegressions outputRoot)
            generationTargets |> List.iter (generateAssignmentRegressionCases outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python]
            |> List.iter (generateNegativeRealSqrt outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python]
            |> List.iter (generatePowerAndZeroRegression outputRoot)
            generatePythonEmptySuites outputRoot
            ["c", C99; "fortran", Fortran; "python", Python]
            |> List.iter (generateArithmeticAndComplexRegression outputRoot)
            generateJavaScriptIntegerDivision outputRoot
            ["c", C99; "fortran", Fortran; "javascript", JavaScript; "php", PHP]
            |> List.iter (generateArithmeticPrecedence outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python]
            |> List.iter (generateComplexMathRegression outputRoot)
            generationTargets |> List.iter (generateIntegerQuotientRegression outputRoot)
            generatePythonSciPy outputRoot
            generatePythonFunctionArrayResults outputRoot
            generateCBessel outputRoot
            generateDistributedC outputRoot
            generateLeadingHyphenC outputRoot
            generateLeadingHyphenFortran outputRoot
            generatePhpTextValidation outputRoot
            generationTargets |> List.iter (generateOutputEscaping outputRoot)
            ["c", C99; "fortran", Fortran; "python", Python]
            |> List.iter (generateTextRead outputRoot)
            for target in ["c", C99; "fortran", Fortran; "python", Python] do
                generateFixedFileIo outputRoot target
                generateSingularSolve outputRoot target
                generateBiCgStabCases outputRoot target
                generateAssociatedLegendreCases outputRoot target
                generateRegressionCases outputRoot target
                for caseName in ["valid"; "literal"; "unordered"; "out-of-range"] do
                    generateSplineValidation outputRoot target caseName
            ["javascript", JavaScript; "php", PHP]
            |> List.iter (generateWebProductValidation outputRoot)
            ["javascript", JavaScript; "php", PHP]
            |> List.iter (generateWebArrayValidation outputRoot)
            generatePhpInitializedArrays outputRoot
            generatePhpJsonSchema outputRoot
            generatePhpLoopExit outputRoot
            generatePhpRandom outputRoot
            ["c", C99; "fortran", Fortran; "python", Python]
            |> List.iter (generateTridiagonalSplines outputRoot)
            generateFortranIntegerAbsBoundary outputRoot
            generateSplineValidation outputRoot ("c", C99) "non-finite-y"
            generateComplexSplineNonFinite outputRoot
            generateCArrayCases outputRoot
            generatePhpUploads outputRoot
            printfn "Generated runtime smoke programs in %s" outputRoot
            0
        |_ ->
            eprintfn "Usage: Aqualis.GeneratedCodeSmoke <output-directory>"
            2
