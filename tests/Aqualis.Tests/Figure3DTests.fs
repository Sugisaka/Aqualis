namespace Aqualis.Tests

open System
open System.Globalization
open System.IO
open System.Text.RegularExpressions
open System.Xml.Linq
open Xunit
open Aqualis

module Figure3DTests =
    let private settings = {DirX=15.;DirY=145.;DirZ=80.;ScaleX=1.5;ScaleY = -0.75;ScaleZ=2.}
    let private pen = Style[stroke.color "#123456";stroke.width 1.5;fill.color "none"]
    let private first = 1.25,-2.5,3.75
    let private last = -4.5,5.25,-6.
    let private vertices = [first;last;(2.,3.,4.)]
    let private render fixedCoordinates draw =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path,Some "figure.svg",HTML)
        if fixedCoordinates then context.html.figFixed(position.Origin,200.,200.) draw
        else context.html.fig position.Origin <| fun (f,_) -> draw f
        context.close()
        XDocument.Load(Path.Combine(output.Path,"figure.svg"))
    let private attribute name (element:XElement) = element.Attribute(XName.Get name).Value
    let private number (text:string) = Double.Parse(text,CultureInfo.InvariantCulture)
    let private value name element = attribute name element |> number
    let private shapes name (document:XDocument) =
        document.Descendants() |> Seq.filter(fun e -> e.Name.LocalName=name) |> Seq.toArray
    let private numbers text =
        Regex.Matches(text,@"[-+]?(?:\d*\.\d+|\d+\.?)(?:[eE][-+]?\d+)?")
        |> Seq.cast<Match> |> Seq.map(fun m -> number m.Value) |> Seq.toArray
    let private close expected actual = Assert.InRange(abs(expected-actual),0.,0.000501)

    [<Fact>]
    let ``figure projections match gensvg for lines polygons circles and arcs`` () =
        use output = new TemporaryDirectory()
        let originalPath = Path.Combine(output.Path,"original.svg")
        svgfile.make originalPath (200.,200.) 1. <| fun svg ->
            svg.line3D(first,last,settings,color.stroke.black 1.)
            let xs,ys,zs = vertices |> List.unzip3
            svg.polygon3D((xs,ys,zs),settings,color.fill.none,color.stroke.black 1.)
            svg.circle3D(first,3.75,settings,color.fill.none,color.stroke.black 1.)
            svg.circle3D(first,3.75,(30.,270.),settings,color.fill.none,color.stroke.black 1.)
        let original = XDocument.Load originalPath
        let figure = render true <| fun f ->
            f.group (100.,100.) <| fun () ->
                f.line3D(pen,first,last,settings,id="line")
                f.polygon3D(pen,vertices,settings,id="polygon")
                f.circle3D(pen,first,3.75,settings,id="circle")
                f.circle3D(pen,first,3.75,(30.,270.),settings,id="arc")
        let paths = shapes "path" original
        let line = shapes "line" figure |> Array.exactlyOne
        let expectedLine = attribute "d" paths.[0] |> numbers
        for i,key in [0,"x1";1,"y1";2,"x2";3,"y2"] do close expectedLine.[i] (value key line+100.)
        Assert.Equal("line",attribute "id" line)
        Assert.Equal(pen.code0,attribute "style" line)
        let expectedPolygon = attribute "d" paths.[1] |> numbers
        let polygon = shapes "polygon" figure |> Array.exactlyOne
        let actualPolygon = attribute "points" polygon |> numbers
        Assert.Equal(expectedPolygon.Length,actualPolygon.Length)
        Array.iter2 (fun expected actual -> close expected (actual+100.)) expectedPolygon actualPolygon
        let oldCircle = shapes "circle" original |> Array.exactlyOne
        let circle = shapes "ellipse" figure |> Array.exactlyOne
        close (value "cx" oldCircle) (value "cx" circle+100.)
        close (value "cy" oldCircle) (value "cy" circle+100.)
        Assert.Equal(value "r" oldCircle,value "rx" circle)
        Assert.Equal(3.75,value "ry" circle)
        let expectedArc = attribute "d" paths.[2] |> numbers
        let arc = shapes "path" figure |> Array.exactlyOne
        let actualArc = attribute "d" arc |> numbers
        Assert.Equal(expectedArc.Length,actualArc.Length)
        for i in 0..expectedArc.Length-1 do
            close expectedArc.[i] (actualArc.[i]+(if List.contains i [0;1;7;8] then 100. else 0.))
        Assert.Equal("arc",attribute "id" arc)

    let private planarCircle plane (f:figure) center radius segments projection =
        match plane with
        | "xy" -> f.circle3Dxy(pen,center,radius,segments,projection,id=plane)
        | "yz" -> f.circle3Dyz(pen,center,radius,segments,projection,id=plane)
        | "zx" -> f.circle3Dzx(pen,center,radius,segments,projection,id=plane)
        | _ -> failwith "Unknown plane"

    [<Theory>]
    [<InlineData("xy",3)>]
    [<InlineData("xy",12)>]
    [<InlineData("yz",3)>]
    [<InlineData("yz",12)>]
    [<InlineData("zx",3)>]
    [<InlineData("zx",12)>]
    let ``planar circles match gensvg sampling and close the final edge`` plane segments =
        use output = new TemporaryDirectory()
        let originalPath = Path.Combine(output.Path,"original.svg")
        svgfile.make originalPath (200.,200.) 1. <| fun svg ->
            match plane with
            | "xy" -> svg.circle3Dxy(first,3.75,segments,settings,color.fill.none,color.stroke.black 1.)
            | "yz" -> svg.circle3Dyz(first,3.75,segments,settings,color.fill.none,color.stroke.black 1.)
            | _ -> svg.circle3Dzx(first,3.75,segments,settings,color.fill.none,color.stroke.black 1.)
        let original = XDocument.Load originalPath
        let expected = attribute "d" (shapes "path" original |> Array.exactlyOne) |> numbers
        let document = render true <| fun f ->
            f.group (100.,100.) <| fun () -> planarCircle plane f first 3.75 segments settings
        let polygon = shapes "polygon" document |> Array.exactlyOne
        let actual = attribute "points" polygon |> numbers
        Assert.Equal(2*(segments+1),expected.Length)
        Assert.Equal(2*segments,actual.Length)
        for i in 0..actual.Length-1 do close expected.[i] (actual.[i]+100.)
        close expected.[0] expected.[expected.Length-2]
        close expected.[1] expected.[expected.Length-1]
        Assert.Equal(plane,attribute "id" polygon)
        Assert.Equal(pen.code0,attribute "style" polygon)

    [<Theory>]
    [<InlineData("xy","0 0 28 32")>]
    [<InlineData("yz","0 0 36 32")>]
    [<InlineData("zx","0 0 36 20")>]
    let ``planar circle bounds include projected vertices and group translations`` plane expectedViewBox =
        let projection = {DirX=0.;DirY=90.;DirZ=0.;ScaleX=2.;ScaleY=3.;ScaleZ=4.}
        let document = render false <| fun f ->
            f.group (30.,-10.) <| fun () -> planarCircle plane f (1.,2.,3.) 2. 4 projection
        Assert.Equal(expectedViewBox,attribute "viewBox" document.Root)
        let polygon = shapes "polygon" document |> Array.exactlyOne
        Assert.Equal("translate(30,-10)",attribute "transform" polygon.Parent)

    [<Fact>]
    let ``planar circles support curried calls and zero radius`` () =
        let document = render true <| fun f ->
            for plane in ["xy";"yz";"zx"] do planarCircle plane f first 3.75 16 settings
            f.circle3Dxy pen settings first 3.75 16
            f.circle3Dyz pen settings first 3.75 16
            f.circle3Dzx pen settings first 3.75 16
            f.circle3Dxy(pen,(1.,2.,3.),0.,3,settings)
        let polygons = shapes "polygon" document
        for i in 0..2 do Assert.Equal(attribute "points" polygons.[i],attribute "points" polygons.[i+3])
        let collapsed = attribute "points" polygons.[6] |> numbers
        Assert.Equal(6,collapsed.Length)
        for i in [2;4] do
            Assert.Equal(collapsed.[0],collapsed.[i])
            Assert.Equal(collapsed.[1],collapsed.[i+1])

    [<Fact>]
    let ``invalid planar circles do not emit output or update bounds`` () =
        let written = ResizeArray<_>()
        let f = figure(written.Add)
        let invalidCalls =
            [ for plane in ["xy";"yz";"zx"] do
                  for count in [-1;0;2] do yield fun () -> planarCircle plane f first 1. count settings
                  yield fun () -> planarCircle plane f first -1. 4 settings
                  yield fun () -> planarCircle plane f first Double.NaN 4 settings
                  yield fun () -> planarCircle plane f (Double.PositiveInfinity,0.,0.) 1. 4 settings
                  yield fun () -> planarCircle plane f first 1. 4 {settings with ScaleZ=Double.NaN}
                  yield fun () -> planarCircle plane f first Double.MaxValue 4 {settings with ScaleX=4.;ScaleY=4.;ScaleZ=4.} ]
        for call in invalidCalls do Assert.Throws<ArgumentException>(call) |> ignore
        Assert.Equal(0.,f.Xmin)
        Assert.Equal(0.,f.Xmax)
        Assert.Equal(0.,f.Ymin)
        Assert.Equal(0.,f.Ymax)
        f.setWriteMode() |> ignore
        for call in invalidCalls do Assert.Throws<ArgumentException>(call) |> ignore
        Assert.Empty(written)

    [<Fact>]
    let ``3D primitives measure projected coordinates and compose outer groups`` () =
        let projection = {DirX=0.;DirY=90.;DirZ=0.;ScaleX=2.;ScaleY=3.;ScaleZ=4.}
        let document = render false <| fun f ->
            f.group (20.,-5.) <| fun () ->
                f.group (10.,-5.) <| fun () ->
                    f.line3D(pen,(0.,0.,0.),(1.,2.,3.),projection)
                    f.polygon3D(pen,[(0.,0.,0.);(1.,0.,0.);(0.,1.,0.)],projection)
                    f.circle3D(pen,(1.,1.,1.),2.,projection)
        Assert.Equal("0 0 34 26",attribute "viewBox" document.Root)
        let line = shapes "line" document |> Array.exactlyOne
        Assert.Equal(-20.,value "x1" line)
        Assert.Equal(26.,value "y1" line)
        Assert.Equal(-6.,value "x2" line)
        Assert.Equal(20.,value "y2" line)
        let circle = shapes "ellipse" document |> Array.exactlyOne
        Assert.Equal(-14.,value "cx" circle)
        Assert.Equal(23.,value "cy" circle)
        Assert.Equal(2.,value "rx" circle)

    [<Fact>]
    let ``curried calls and separate polygon coordinate lists match tuple calls`` () =
        let document = render true <| fun f ->
            f.line3D(pen,first,last,settings)
            f.line3D pen settings first last
            f.polygon3D(pen,vertices,settings)
            f.polygon3D pen settings vertices
            f.polygon3D(pen,List.unzip3 vertices,settings)
            f.circle3D(pen,first,3.75,settings)
            f.circle3D pen settings first 3.75
        let lines = shapes "line" document
        for key in ["x1";"y1";"x2";"y2"] do Assert.Equal(attribute key lines.[0],attribute key lines.[1])
        let polygons = shapes "polygon" document
        for polygon in polygons do Assert.Equal(attribute "points" polygons.[0],attribute "points" polygon)
        let circles = shapes "ellipse" document
        for key in ["cx";"cy";"rx";"ry"] do Assert.Equal(attribute key circles.[0],attribute key circles.[1])

    [<Fact>]
    let ``3D arcs use degrees and counterclockwise wrapping and whole circles`` () =
        let projection = {DirX=0.;DirY=90.;DirZ=0.;ScaleX=1.;ScaleY=1.;ScaleZ=1.}
        let document = render true <| fun f ->
            f.circle3D(pen,(10.,20.,30.),5.,(270.,0.),projection)
            f.circle3D(pen,(10.,20.,30.),5.,(0.,360.),projection)
        let paths = shapes "path" document
        Assert.Equal("M 40 -15 A 5 5 0 0 0 45 -20",attribute "d" paths.[0])
        Assert.Equal("M 45 -20 A 5 5 0 0 0 35 -20 A 5 5 0 0 0 45 -20",attribute "d" paths.[1])

    [<Fact>]
    let ``invalid projection and geometry inputs leave no output or measured bounds`` () =
        let written = ResizeArray<_>()
        let f = figure(written.Add)
        let invalidCalls =
            [ (fun () -> f.line3D(pen,first,last,{settings with DirY=Double.NaN}))
              (fun () -> f.line3D(pen,first,(1.,Double.PositiveInfinity,0.),settings))
              (fun () -> f.line3D(pen,(2.,0.,0.),last,{settings with DirX=0.;ScaleX=Double.MaxValue}))
              (fun () -> f.polygon3D(pen,([0.;1.],[0.],[0.;1.]),settings))
              (fun () -> f.polygon3D(pen,[first;(0.,Double.NaN,0.)],settings))
              (fun () -> f.circle3D(pen,first,-1.,settings))
              (fun () -> f.circle3D(pen,first,1.,(0.,Double.NaN),settings)) ]
        for call in invalidCalls do Assert.Throws<ArgumentException>(call) |> ignore
        Assert.Equal(0.,f.Xmin)
        Assert.Equal(0.,f.Xmax)
        f.setWriteMode() |> ignore
        for call in invalidCalls do Assert.Throws<ArgumentException>(call) |> ignore
        Assert.Empty(written)

    [<Fact>]
    let ``projection scales may be negative and coordinates retain invariant decimals`` () =
        let previous = CultureInfo.CurrentCulture
        try
            CultureInfo.CurrentCulture <- CultureInfo "fr-FR"
            let projection = {DirX=360.;DirY = -270.;DirZ=180.;ScaleX = -2.;ScaleY=3.;ScaleZ=0.5}
            let document = render true <| fun f ->
                f.circle3D(pen,(1.25,2.5,3.),3.75,projection)
            let circle = shapes "ellipse" document |> Array.exactlyOne
            Assert.Equal("-4",attribute "cx" circle)
            Assert.Equal("-7.5",attribute "cy" circle)
            Assert.Equal("3.75",attribute "rx" circle)
        finally
            CultureInfo.CurrentCulture <- previous
