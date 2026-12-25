namespace Aqualis.Tests

open System.IO
open System.Reflection
open Xunit
open Aqualis

module ArraySizeGenerationTests =
    let private languages = [Fortran; C99; Python; JavaScript; PHP; LaTeX; HTML; HTMLSequenceDiagram; Numeric]

    [<Fact>]
    let ``foreach nests the contiguous axis innermost for matrices and tensors`` () =
        for language in [Fortran; C99; JavaScript; Python] do
            use output = new TemporaryDirectory()
            use context = new Aqualis(Some output.Path, Some "loops.txt", language)
            let matrix = context.var.i2("grid", 3, 4)
            let tensor = context.var.i3("volume", 3, 4, 2)
            matrix.foreach ignore
            matrix.Foreach ("colA", "colB") ignore
            tensor.foreach ignore
            tensor.Foreach ("dimA", "dimB", "dimC") ignore
            let withExit = language = C99 || language = Fortran
            if withExit then
                matrix.foreach_exit ignore
                matrix.Foreach_exit ("rowA", "rowB") ignore
                tensor.foreach_exit ignore
                tensor.Foreach_exit ("axisA", "axisB", "axisC") ignore
            context.close()
            let source = File.ReadAllText(Path.Combine(output.Path, "loops.txt"))
            let order name =
                System.Text.RegularExpressions.Regex.Matches(source, name + @"_size[\[(](\d+)")
                |> Seq.map (fun m -> m.Groups[1].Value)
                |> String.concat ""
            let axes2,axes3 =
                match language with
                | Fortran -> "21","321"
                | Python -> "01","012"
                | _ -> "10","210"
            let repeats = if withExit then 4 else 2
            Assert.Equal(String.replicate repeats axes2, order "grid")
            Assert.Equal(String.replicate repeats axes3, order "volume")

    [<Fact>]
    let ``named array sizes preserve expressions rendering contexts and public API`` () =
        let generated =
            languages
            |> List.map (fun language ->
                use context = Aqualis.BlankWriter language
                let sizes =
                    [for dynamic in [false; true] do
                        let a = base1(Dt, Var1((if dynamic then A1 0 else A1 4), "vector"), context)
                        let b = base2(Dt, Var2((if dynamic then A2(0,0) else A2(4,5)), "matrix"), context)
                        let c = base3(Dt, Var3((if dynamic then A3(0,0,0) else A3(4,5,6)), "tensor"), context)
                        yield! [a.size1; b.size1; b.size2; c.size1; c.size2; c.size3]]
                let rendered =
                    sizes |> List.map (fun size ->
                        Assert.Same(context, size.Context)
                        sprintf "%A | %s" size.Expr (size.Expr.eval context))
                string language + "\n" + String.concat "\n" rendered)
            |> String.concat "\n--- language ---\n"
        let api =
            [typeof<base1>; typeof<base2>; typeof<base3>]
            |> List.collect (fun t ->
                t.GetMembers(BindingFlags.Public ||| BindingFlags.Instance ||| BindingFlags.DeclaredOnly)
                |> Array.map (fun memberInfo -> t.Name + ": " + string memberInfo)
                |> Array.toList)
            |> List.sort |> String.concat "\n"
        let actual = generated + "\n--- API ---\n" + api
        let golden = TestHelpers.goldenPath "arrays" "sizes.txt"
        Assert.Equal(File.ReadAllText(golden).Replace("\r\n", "\n"), actual)

    [<Fact>]
    let ``computed arrays return their original size values and contexts`` () =
        for language in languages do
            use context = Aqualis.BlankWriter language
            use extentContext = Aqualis.BlankWriter language
            let first = int0(Int 4, extentContext)
            let second = int0(Var(It 4,"extent",NaN), extentContext)
            let third = int0(Int 6, extentContext)
            let a = base1(Dt, Arx1(first, fun _ -> Dbl 0.0), context)
            let b = base2(Dt, Arx2(first, second, fun _ -> Dbl 0.0), context)
            let c = base3(Dt, Arx3(first, second, third, fun _ -> Dbl 0.0), context)
            for expected,actual in [first,a.size1; first,b.size1; second,b.size2; first,c.size1; second,c.size2; third,c.size3] do
                Assert.Same(expected, actual)
                Assert.Same(extentContext, actual.Context)
