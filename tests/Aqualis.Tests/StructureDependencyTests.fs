namespace Aqualis.Tests

open System
open System.IO
open Xunit
open Aqualis

module StructureDependencyTests =
    let private writeStructures (context:Aqualis) path =
        use writer = new codeWriter(path, 2, C99)
        context.str.Def_Structure writer
        writer.close()

    [<Fact>]
    let ``structure dependencies are emitted before their users`` () =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path, Some "acyclic-body.c", C99)
        let structurePath = Path.Combine(output.Path, "acyclic-structures.c")
        context.cstr.addstructure "leaf"
        context.cstr.addmember("leaf", (Dt, A0, "value"))
        context.cstr.addstructure "branch"
        context.cstr.addmember("branch", (Structure "leaf", A0, "leaf"))
        writeStructures context structurePath
        let generated = File.ReadAllText structurePath
        let leafPosition = generated.IndexOf("typedef struct _leaf")
        let branchPosition = generated.IndexOf("typedef struct _branch")
        Assert.True(leafPosition >= 0)
        Assert.True(branchPosition > leafPosition)

    [<Fact>]
    let ``C structure members omit initializers for pointers and fixed fields`` () =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path, Some "body.c", C99)
        let path = Path.Combine(output.Path, "fields.c")
        context.str.reg("field", "sample")
        context.str.i1("field", "sample", "indices") |> ignore
        context.str.z2("field", "sample", "farfieldS") |> ignore
        context.str.d3("field", "sample", "volume") |> ignore
        context.cstr.addmember("field", (Structure "string", A0, "label"))
        writeStructures context path
        let generated = File.ReadAllText path
        Assert.Contains("int *indices;", generated)
        Assert.Contains("double complex *farfieldS;", generated)
        Assert.Contains("int farfieldS_size[2];", generated)
        Assert.Contains("double *volume;", generated)
        Assert.Contains("char *label;", generated)
        Assert.DoesNotContain("=", generated)

    [<Fact>]
    let ``C initializes every dynamically allocated structure element in all ranks`` () =
        use output = new TemporaryDirectory()
        Compile [C99] output.Path "structures" "1.0" <| fun context ->
            let point = geometry.point2.Descriptor
            let line = structureArray1<geometry.point2>(point,"line",0,context)
            let plane = structureArray2<geometry.point2>(point,"plane",0,0,context)
            let cube = structureArray3<geometry.point2>(point,"cube",0,0,0,context)
            context.str.z2("point2",line[0].Name,"data") |> ignore
            line.allocate 2
            plane.allocate(2,3)
            cube.allocate(2,3,4)
            let numeric = context.var.d1 "numeric"
            numeric.allocate 2
        let generated = File.ReadAllText(Path.Combine(output.Path, "structures.c"))
        for name,rank in ["line",1; "plane",2; "cube",3] do
            let count = [for i in 0..rank-1 -> $"(size_t){name}_size[{i}]"] |> String.concat " * "
            Assert.Contains($"point2 *{name} = NULL;", generated)
            Assert.Contains($"aqualis_i < {count};", generated)
            Assert.Contains($"{name}[aqualis_i] = (point2){{0}};", generated)
        Assert.Contains("double *numeric = NULL;", generated)
        Assert.DoesNotContain("numeric[aqualis_i]", generated)

    [<Fact>]
    let ``self-referencing structure dependency is rejected`` () =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path, Some "self-cycle-body.c", C99)
        let structurePath = Path.Combine(output.Path, "self-cycle-structures.c")
        context.cstr.addstructure "node"
        context.cstr.addmember("node", (Structure "node", A0, "next"))
        let error =
            Assert.Throws<InvalidOperationException>(Action(fun () ->
                writeStructures context structurePath))
        Assert.Contains("Circular structure dependency detected: node -> node", error.Message)
        Assert.Equal("", File.ReadAllText structurePath)

    [<Fact>]
    let ``cycle in a disconnected structure component is rejected`` () =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path, Some "mutual-cycle-body.c", C99)
        let structurePath = Path.Combine(output.Path, "mutual-cycle-structures.c")
        context.cstr.addstructure "independent"
        context.cstr.addmember("independent", (Dt, A0, "value"))
        context.cstr.addstructure "alpha"
        context.cstr.addstructure "beta"
        context.cstr.addmember("alpha", (Structure "beta", A0, "beta"))
        context.cstr.addmember("beta", (Structure "alpha", A0, "alpha"))
        let error =
            Assert.Throws<InvalidOperationException>(Action(fun () ->
                writeStructures context structurePath))
        Assert.StartsWith("Circular structure dependency detected:", error.Message)
        Assert.Contains("alpha", error.Message)
        Assert.Contains("beta", error.Message)
        Assert.Equal("", File.ReadAllText structurePath)
