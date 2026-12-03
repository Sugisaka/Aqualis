namespace Aqualis.Tests

open System
open System.Globalization
open System.IO
open System.Text.RegularExpressions
open System.Xml.Linq
open Xunit
open Aqualis

module FigureGroupTests =
    let private render draw =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path, Some "figure.html", HTML)
        context.html.fig position.Origin <| fun (f,_) -> draw f
        context.close()
        File.ReadAllText(Path.Combine(output.Path,"figure.html")) |> XDocument.Parse

    let private attribute name (element:XElement) = element.Attribute(XName.Get name).Value
    let private numbers text =
        Regex.Matches(text,@"[-+]?(?:\d*\.\d+|\d+\.?)(?:[eE][-+]?\d+)?")
        |> Seq.cast<Match>
        |> Seq.map (fun m -> Double.Parse(m.Value,CultureInfo.InvariantCulture))
        |> Seq.toArray

    // Compare page-space geometry independently of the generated SVG's crop and local coordinates.
    let private geometry (document:XDocument) =
        let root = document.Root
        let style = attribute "style" root
        let margin name = Regex.Match(style,name + @":\s*([-\d.]+)px").Groups.[1].Value |> fun s -> Double.Parse(s,CultureInfo.InvariantCulture)
        root.Descendants()
        |> Seq.filter (fun e -> e.Name.LocalName <> "g")
        |> Seq.map (fun e ->
            let mutable dx = margin "margin-left"
            let mutable dy = margin "margin-top"
            for group in e.Ancestors() |> Seq.filter (fun p -> p.Name.LocalName="g") do
                let translation = attribute "transform" group |> numbers
                dx <- dx+translation.[0]
                dy <- dy+translation.[1]
            let n name = attribute name e |> fun s -> Double.Parse(s,CultureInfo.InvariantCulture)
            let coordinates =
                match e.Name.LocalName with
                | "line" -> [|n "x1"+dx;n "y1"+dy;n "x2"+dx;n "y2"+dy|]
                | "rect" -> [|n "x"+dx;n "y"+dy;n "width";n "height"|]
                | "ellipse" -> [|n "cx"+dx;n "cy"+dy;n "rx";n "ry"|]
                | "polygon" | "polyline" -> attribute "points" e |> numbers |> Array.mapi(fun i p -> p+(if i%2=0 then dx else dy))
                | other -> failwith ("Unexpected primitive: "+other)
            e.Name.LocalName,attribute "style" e,coordinates)
        |> Seq.toArray

    [<Fact>]
    let ``nested translations preserve bounds and page-space geometry for every static primitive`` () =
        let s = Style[stroke.width 1.5;stroke.color "#123456"]
        let grouped = render <| fun f ->
            f.group (100.5,-30.25) <| fun () ->
                f.line s (position(-10.,4.)) (position(20.,14.))
                f.group (-50.75,80.5) <| fun () ->
                    f.rect s (position(2.,3.)) 4 6
                    f.ellipse s (position(5.,7.)) 3 2
                    f.polygon s [position(0.,0.);position(4.,8.);position(8.,0.)]
                f.polyLine s [position(0.,20.);position(10.,30.)]
            f.line s (position(-20.,-10.)) (position(-5.,5.))
        let flattened = render <| fun f ->
            f.line s (position(90.5,-26.25)) (position(120.5,-16.25))
            f.rect s (position(51.75,53.25)) 4 6
            f.ellipse s (position(54.75,57.25)) 3 2
            f.polygon s [position(49.75,50.25);position(53.75,58.25);position(57.75,50.25)]
            f.polyLine s [position(100.5,-10.25);position(110.5,-0.25)]
            f.line s (position(-20.,-10.)) (position(-5.,5.))
        Assert.Equal("0 0 160.5 105.5",attribute "viewBox" grouped.Root)
        Assert.Equal(attribute "style" flattened.Root,attribute "style" grouped.Root)
        Assert.Equal(attribute "viewBox" flattened.Root,attribute "viewBox" grouped.Root)
        let groups = grouped.Descendants() |> Seq.filter(fun e -> e.Name.LocalName="g") |> Seq.toArray
        Assert.Equal(2,groups.Length)
        Assert.Same(groups.[0],groups.[1].Parent)
        let expected,actual = geometry flattened,geometry grouped
        Assert.Equal(expected.Length,actual.Length)
        for i in 0..expected.Length-1 do
            let ek,es,ec = expected.[i]
            let ak,ast,ac = actual.[i]
            Assert.Equal(ek,ak)
            Assert.Equal(es,ast)
            Assert.Equal(ec.Length,ac.Length)
            for j in 0..ec.Length-1 do Assert.Equal(ec.[j],ac.[j],9)

    [<Fact>]
    let ``group translation is restored after a failing bounds callback`` () =
        // The original one-argument constructor continues to support bounds collection.
        let f = figure(fun _ -> ())
        Assert.Throws<InvalidOperationException>(fun () ->
            f.group (1000.,2000.) <| fun () ->
                f.group (-300.,400.) <| fun () -> raise (InvalidOperationException "stop")) |> ignore
        f.line Style.blank (position(2.,3.)) (position(5.,7.))
        Assert.Equal(2.,f.Xmin)
        Assert.Equal(5.,f.Xmax)
        Assert.Equal(3.,f.Ymin)
        Assert.Equal(7.,f.Ymax)

    [<Fact>]
    let ``group transform uses invariant decimals and retains element IDs`` () =
        let previous = CultureInfo.CurrentCulture
        try
            CultureInfo.CurrentCulture <- CultureInfo "fr-FR"
            let document = render <| fun f ->
                f.group (0.017927,1.25) <| fun () ->
                    f.line "moving-line" Style.blank (position(0.,0.)) (position(10.,20.))
            let group = document.Root.Elements() |> Seq.exactlyOne
            Assert.Equal("translate(0.017927,1.25)",attribute "transform" group)
            Assert.Equal("moving-line",attribute "id" (group.Elements() |> Seq.exactlyOne))
        finally
            CultureInfo.CurrentCulture <- previous

    [<Theory>]
    [<InlineData(Double.NaN,0.)>]
    [<InlineData(0.,Double.PositiveInfinity)>]
    let ``group rejects nonfinite translations before executing content`` dx dy =
        let f = figure(fun _ -> ())
        let mutable called = false
        Assert.Throws<ArgumentException>(fun () -> f.group (dx,dy) (fun () -> called <- true)) |> ignore
        Assert.False(called)
