namespace Aqualis.Tests

open System
open System.IO
open System.Xml.Linq
open Xunit
open Aqualis

module PixelGridTests =
    let private render draw =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path,Some "pixels.svg",HTML)
        context.html.figFixed(position.Origin,200.,150.) draw
        context.close()
        XDocument.Load(Path.Combine(output.Path,"pixels.svg"))

    let private attribute name (e:XElement) = e.Attribute(XName.Get name).Value
    let private rectangles (document:XDocument) =
        document.Descendants() |> Seq.filter(fun e -> e.Name.LocalName="rect") |> Seq.toArray
    let private tileFill e =
        attribute "style" e |> fun s -> s.Split(';') |> Array.map(fun item -> item.Trim().Split(':',2))
        |> Array.filter(fun item -> item.[0]="fill") |> Array.last |> fun item -> item.[1].Trim()

    [<Fact>]
    let ``gray tiles use top-down rows and preserve fractional origins sizes and gaps`` () =
        let document = render <| fun f ->
            f.group (10.25,-2.5) <| fun () ->
                f.pixelGrid(position(1.5,2.25),2.5,[[0;128;255];[64;192;32]],gap=0.75)
        let tiles = rectangles document
        Assert.Equal(6,tiles.Length)
        Assert.Equal<string array>([|"#000000";"#808080";"#FFFFFF";"#404040";"#C0C0C0";"#202020"|],Array.map tileFill tiles)
        Assert.Equal<string array>([|"1.5";"4.75";"8";"1.5";"4.75";"8"|],Array.map(attribute "x") tiles)
        Assert.Equal<string array>([|"2.25";"2.25";"2.25";"5.5";"5.5";"5.5"|],Array.map(attribute "y") tiles)
        for tile in tiles do
            Assert.Equal("2.5",attribute "width" tile)
            Assert.Equal("2.5",attribute "height" tile)
            Assert.Equal("translate(10.25,-2.5)",attribute "transform" tile.Parent)

    [<Fact>]
    let ``binary palette supports transparent overlays borders and opacity`` () =
        let document = render <| fun f ->
            f.pixelGrid(position(30.,40.),12.,[[0;1];[1;0]],PixelColor.binary("none","#ff00ff"),
                        style=Style[stroke.color "#000000";stroke.width 1.25;fill.opacity 0.2])
        let tiles = rectangles document
        Assert.Equal<string array>([|"none";"#ff00ff";"#ff00ff";"none"|],Array.map tileFill tiles)
        for tile in tiles do
            Assert.Contains("stroke: #000000",attribute "style" tile)
            Assert.Contains("stroke-width: 1.25px",attribute "style" tile)
            Assert.Contains("fill-opacity: 0.2",attribute "style" tile)

    [<Fact>]
    let ``custom values normalized gray and RGB colors require no image files`` () =
        let gray = render <| fun f -> f.pixelGrid(position.Origin,8.,[[0.;0.5;1.]],PixelColor.gray)
        Assert.Equal<string array>([|"#000000";"#808080";"#FFFFFF"|],rectangles gray |> Array.map tileFill)
        let rgb = render <| fun f -> f.pixelGrid(position.Origin,8.,[[(255,0,0);(0,128,255)]],PixelColor.rgb)
        Assert.Equal<string array>([|"#FF0000";"#0080FF"|],rectangles rgb |> Array.map tileFill)
        let custom = render <| fun f -> f.pixelGrid(position.Origin,8.,[["dark";"light"]],fun v -> if v="dark" then "#2463ad" else "#e7edf5")
        Assert.Equal<string array>([|"#2463ad";"#e7edf5"|],rectangles custom |> Array.map tileFill)
        Assert.Empty(rgb.Descendants() |> Seq.filter(fun e -> e.Name.LocalName="image"))

    [<Fact>]
    let ``bounds-based figures include translated tile extents and exclude trailing gaps`` () =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path,Some "bounds.svg",HTML)
        context.html.fig position.Origin <| fun (f,_) ->
            f.group (100.,-30.) <| fun () ->
                f.pixelGrid(position(4.,8.),2.5,[[0;128;255];[0;128;255]],gap=0.75)
        context.close()
        let root = XDocument.Load(Path.Combine(output.Path,"bounds.svg")).Root
        Assert.Equal("0 0 29 25.75",attribute "viewBox" root)
        Assert.Contains("margin-left: 94px",attribute "style" root)
        Assert.Contains("margin-top: -32px",attribute "style" root)

    [<Fact>]
    let ``empty images emit no rectangles`` () =
        let document = render <| fun f ->
            f.pixelGrid(position.Origin,10.,([]:int list list))
            f.pixelGrid(position.Origin,10.,[[];[]])
        Assert.Empty(rectangles document)

    [<Fact>]
    let ``invalid values and ragged images never emit partial tiles`` () =
        let written = ResizeArray<string * Atr list>()
        let f = figure(written.Add)
        f.setFixedWriteMode()
        Assert.Throws<ArgumentException>(fun () -> f.pixelGrid(position.Origin,10.,[[0;255];[128;256]])) |> ignore
        Assert.Empty(written)
        Assert.Throws<ArgumentException>(fun () -> f.pixelGrid(position.Origin,10.,[[0;255];[128]])) |> ignore
        Assert.Empty(written)
        Assert.Throws<ArgumentException>(fun () -> f.pixelGrid(position.Origin,10.,[[0;1]],fun _ -> "")) |> ignore
        Assert.Empty(written)

    [<Theory>]
    [<InlineData(0.,0.)>]
    [<InlineData(-1.,0.)>]
    [<InlineData(Double.NaN,0.)>]
    [<InlineData(1.,-1.)>]
    [<InlineData(1.,Double.PositiveInfinity)>]
    let ``invalid pixel dimensions are rejected`` size gap =
        let f = figure(fun _ -> ())
        Assert.Throws<ArgumentException>(fun () -> f.pixelGrid(position.Origin,size,[[0]],gap=gap)) |> ignore

    [<Fact>]
    let ``color mappings reject values outside their declared ranges`` () =
        for value in [-1;256] do Assert.Throws<ArgumentException>(fun () -> PixelColor.gray8 value |> ignore) |> ignore
        for value in [-0.1;1.1;Double.NaN;Double.PositiveInfinity] do
            Assert.Throws<ArgumentException>(fun () -> PixelColor.gray value |> ignore) |> ignore
        Assert.Throws<ArgumentException>(fun () -> PixelColor.binary("black","white") 2 |> ignore) |> ignore
        Assert.Throws<ArgumentException>(fun () -> PixelColor.rgb(0,256,0) |> ignore) |> ignore
