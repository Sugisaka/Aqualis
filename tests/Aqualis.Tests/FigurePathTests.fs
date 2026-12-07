namespace Aqualis.Tests

open System
open System.IO
open System.Xml.Linq
open Xunit
open Aqualis
open Aqualis.FigurePath

module FigurePathTests =
    let private render fixedCoordinates draw =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path,Some "connected.svg",HTML)
        if fixedCoordinates then
            context.html.figFixed(position.Origin,100.,100.) draw
        else
            context.html.fig position.Origin <| fun (f,_) -> draw f
        context.close()
        XDocument.Load(Path.Combine(output.Path,"connected.svg"))

    let private attribute name (element:XElement) = element.Attribute(XName.Get name).Value
    let private shapes name (document:XDocument) =
        document.Descendants() |> Seq.filter(fun e -> e.Name.LocalName=name) |> Seq.toArray
    let private semicircle:FigurePath.Arc =
        {Center=position.Origin;Radius=D 10.;StartAngle=D 0.;EndAngle=asm.pi}

    [<Fact>]
    let ``record callbacks pass each segment's endpoints and produce one continuous path`` () =
        let document = render true <| fun f ->
            f.path ("#231815","none") <| fun () ->
                f.arc semicircle <| fun (p1,p2) ->
                    Assert.Equal(10.,p1.x)
                    Assert.Equal(0.,p1.y)
                    Assert.Equal(-10.,p2.x)
                    Assert.Equal(0.,p2.y)
                    f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun (q1,q2) ->
                        Assert.Same(p2,q1)
                        Assert.Equal(-9.,q2.x)
                        Assert.Equal(0.,q2.y)
        let path = shapes "path" document |> Array.exactlyOne
        Assert.Equal("M 10 0 A 10 10 0 0 0 -10 0 L -9 0",attribute "d" path)
        Assert.Equal("stroke: #231815; fill: none",attribute "style" path)
        Assert.Empty(shapes "line" document)

    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``close joins the arc and line to the start with Z without changing bounds`` fixedCoordinates =
        let document = render fixedCoordinates <| fun f ->
            f.path ("#231815","white") <| fun () ->
                f.arc semicircle <| fun (_,p2) ->
                    f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ ->
                        f.close()
        let path = shapes "path" document |> Array.exactlyOne
        let expected = if fixedCoordinates then "M 10 0 A 10 10 0 0 0 -10 0 L -9 0 Z" else "M 30 20 A 10 10 0 0 0 10 20 L 11 20 Z"
        Assert.Equal(expected,attribute "d" path)
        if not fixedCoordinates then Assert.Equal("0 0 40 30",attribute "viewBox" document.Root)

    [<Fact>]
    let ``segments after close start at the original path start across group changes`` () =
        let document = render true <| fun f ->
            f.path ("black","none") <| fun () ->
                f.group (30.,-10.) <| fun () ->
                    f.arc semicircle <| fun _ -> ()
                f.close()
                Assert.Throws<ArgumentException>(fun () ->
                    f.line {StartPoint=position(20.,-10.);EndPoint=position(21.,-10.)} <| fun _ -> ()) |> ignore
                f.line {StartPoint=position(40.,-10.);EndPoint=position(50.,-10.)} <| fun _ ->
                    f.close()
        let path = shapes "path" document |> Array.exactlyOne
        Assert.Equal("M 40 -10 A 10 10 0 0 0 20 -10 Z L 50 -10 Z",attribute "d" path)
        Assert.Empty(shapes "g" document)

    [<Fact>]
    let ``close ignores empty paths and repeated closing and requires a path scope`` () =
        let empty = render true <| fun f ->
            f.path ("black","none") <| fun () -> f.close()
        Assert.Empty(shapes "path" empty)
        let document = render true <| fun f ->
            f.path ("black","none") <| fun () ->
                f.close()
                f.arc semicircle <| fun _ ->
                    f.close()
                    f.close()
            Assert.Throws<InvalidOperationException>(fun () -> f.close()) |> ignore
        Assert.Equal("M 10 0 A 10 10 0 0 0 -10 0 Z",attribute "d" (shapes "path" document |> Array.exactlyOne))

    [<Fact>]
    let ``failed closed paths do not leak commands bounds or the starting position`` () =
        let written = ResizeArray<_>()
        let f = figure(written.Add)
        Assert.Throws<InvalidOperationException>(fun () ->
            f.path ("black","none") <| fun () ->
                f.arc semicircle <| fun _ ->
                    f.close()
                    raise (InvalidOperationException "stop")) |> ignore
        Assert.Equal(0.,f.Xmin)
        Assert.Equal(0.,f.Xmax)
        f.setWriteMode() |> ignore
        f.path ("black","none") <| fun () ->
            f.line {StartPoint=position(50.,60.);EndPoint=position(70.,80.)} <| fun _ -> f.close()
        let _,attributes = written |> Seq.exactlyOne
        Assert.Equal("M 60 70 L 80 90 Z",attributes |> List.find(fun a -> a.name="d") |> fun a -> a.value)

    [<Fact>]
    let ``lines and arcs can alternate and callbacks retain their own endpoints`` () =
        let document = render true <| fun f ->
            f.path ("black","white") <| fun () ->
                f.line {StartPoint=position(11.,0.);EndPoint=position(10.,0.)} <| fun (p1,p2) ->
                    f.arc semicircle <| fun (_,arcEnd) ->
                        f.line {StartPoint=arcEnd;EndPoint=arcEnd+position(1.,0.)} <| fun _ -> ()
                    Assert.Equal(11.,p1.x)
                    Assert.Equal(10.,p2.x)
        let path = shapes "path" document |> Array.exactlyOne
        Assert.Equal("M 11 0 L 10 0 A 10 10 0 0 0 -10 0 L -9 0",attribute "d" path)

    [<Theory>]
    [<InlineData(1.5,0.,"M 0 10 A 10 10 0 0 0 10 0 L 11 0")>]
    [<InlineData(0.,1.5,"M 10 0 A 10 10 0 1 0 0 10 L 1 10")>]
    [<InlineData(0.,2.,"M 10 0 A 10 10 0 0 0 -10 0 A 10 10 0 0 0 10 0 L 11 0")>]
    [<InlineData(0.,0.,"M 10 0 L 11 0")>]
    let ``record arcs share standalone arc wrapping and full circle semantics`` startPi endPi expected =
        let document = render true <| fun f ->
            f.path ("black","none") <| fun () ->
                f.arc {semicircle with StartAngle=D(startPi*Math.PI);EndAngle=D(endPi*Math.PI)} <| fun (_,p2) ->
                    f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ -> ()
        Assert.Equal(expected,attribute "d" (shapes "path" document |> Array.exactlyOne))

    [<Fact>]
    let ``measured connected paths include arc extrema and nested outer translations`` () =
        let document = render false <| fun f ->
            f.group (20.,-5.) <| fun () ->
                f.group (10.,-5.) <| fun () ->
                    f.path ("black","none") <| fun () ->
                        f.arc semicircle <| fun (_,p2) ->
                            f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ -> ()
        Assert.Equal("0 0 40 30",attribute "viewBox" document.Root)
        let path = shapes "path" document |> Array.exactlyOne
        Assert.Equal("M 0 30 A 10 10 0 0 0 -20 30 L -19 30",attribute "d" path)
        Assert.Equal("translate(10,-5)",attribute "transform" path.Parent)

    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``groups within a connected path translate commands and keep local callback endpoints`` fixedCoordinates =
        let document = render fixedCoordinates <| fun f ->
            f.path ("black","none") <| fun () ->
                f.group (30.,-10.) <| fun () ->
                    f.arc semicircle <| fun (_,p2) ->
                        Assert.Equal(-10.,p2.x)
                        Assert.Equal(0.,p2.y)
                        f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ -> ()
        let expected = if fixedCoordinates then "M 40 -10 A 10 10 0 0 0 20 -10 L 21 -10" else "M 30 20 A 10 10 0 0 0 10 20 L 11 20"
        Assert.Equal(expected,attribute "d" (shapes "path" document |> Array.exactlyOne))
        Assert.Empty(shapes "g" document)
        if not fixedCoordinates then Assert.Equal("0 0 40 30",attribute "viewBox" document.Root)

    [<Fact>]
    let ``constant expressions simplify and existing overloads and animation records coexist`` () =
        let animatedLine:Aqualis.Line = {Start={X=(fun _ -> D 0.);Y=(fun _ -> D 0.)};End={X=(fun _ -> D 1.);Y=(fun _ -> D 1.)}}
        let animatedArc:Aqualis.Arc = {center=animatedLine.Start;radius=(fun _ -> D 10.);angle1=(fun _ -> D 0.);angle2=(fun _ -> D 180.)}
        Assert.NotNull(animatedArc)
        let document = render true <| fun f ->
            f.line Style.blank position.Origin (position(1.,1.))
            f.line(Style.blank,position.Origin,position(1.,1.),id="old-line")
            f.arc Style.blank position.Origin 10. (0.,Math.PI)
            f.arc(Style.blank,position.Origin,10.,0.,Math.PI,id="old-arc")
            f.path(Style.blank,[SvgPathCommand.MoveTo position.Origin],id="old-path")
            f.path ("black","none") <| fun () ->
                f.arc {semicircle with Radius=D 5.*D 2.} <| fun _ -> ()
        Assert.Equal(2,(shapes "line" document).Length)
        let paths = shapes "path" document
        Assert.Equal(4,paths.Length)
        Assert.Equal("M 10 0 A 10 10 0 0 0 -10 0",attribute "d" paths.[3])

    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``failed scopes leave no partial output or bounds and allow subsequent paths`` writeMode =
        let written = ResizeArray<_>()
        let f = figure(written.Add)
        if writeMode then f.setWriteMode() |> ignore
        Assert.Throws<InvalidOperationException>(fun () ->
            f.path ("black","none") <| fun () ->
                f.arc semicircle <| fun _ -> raise (InvalidOperationException "stop")) |> ignore
        Assert.Empty(written)
        Assert.Equal(0.,f.Xmin)
        Assert.Equal(0.,f.Xmax)
        f.path ("black","none") <| fun () ->
            f.line {StartPoint=position(1.,2.);EndPoint=position(3.,4.)} <| fun _ -> ()
        if writeMode then Assert.Single(written) |> ignore
        else
            Assert.Equal(1.,f.Xmin)
            Assert.Equal(3.,f.Xmax)

    [<Fact>]
    let ``disconnected segments fail before mutating the current path`` () =
        let document = render true <| fun f ->
            f.path ("black","none") <| fun () ->
                f.arc semicircle <| fun (_,p2) ->
                    Assert.Throws<ArgumentException>(fun () ->
                        f.line {StartPoint=position(1000.,2000.);EndPoint=position(3000.,4000.)} <| fun _ -> ()) |> ignore
                    f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ -> ()
        Assert.Equal("M 10 0 A 10 10 0 0 0 -10 0 L -9 0",attribute "d" (shapes "path" document |> Array.exactlyOne))

    [<Fact>]
    let ``segments outside a scope and nested path scopes fail with useful errors`` () =
        let f = figure(ignore)
        Assert.Throws<InvalidOperationException>(fun () -> f.arc semicircle <| fun _ -> ()) |> ignore
        Assert.Throws<InvalidOperationException>(fun () ->
            f.line {StartPoint=position.Origin;EndPoint=position(1.,0.)} <| fun _ -> ()) |> ignore
        f.path ("black","none") <| fun () ->
            Assert.Throws<InvalidOperationException>(fun () -> f.path ("red","none") <| fun () -> ()) |> ignore
            f.arc semicircle <| fun _ -> ()
        Assert.Equal(-10.,f.Xmin)

    [<Theory>]
    [<InlineData(-1.,0.,1.)>]
    [<InlineData(Double.NaN,0.,1.)>]
    [<InlineData(10.,Double.PositiveInfinity,1.)>]
    [<InlineData(10.,0.,Double.NaN)>]
    let ``invalid record arc values do not execute endpoint callbacks`` radius startAngle endAngle =
        let f = figure(ignore)
        let mutable called = false
        Assert.Throws<ArgumentException>(fun () ->
            f.path ("black","none") <| fun () ->
                f.arc {semicircle with Radius=D radius;StartAngle=D startAngle;EndAngle=D endAngle} <| fun _ -> called<-true) |> ignore
        Assert.False(called)
        Assert.Equal(0.,f.Xmin)

    [<Fact>]
    let ``runtime expressions and nonfinite line coordinates are rejected`` () =
        let f = figure(ignore)
        let runtime = double0(Var(Dt,"radius",NaN))
        Assert.Throws<ArgumentException>(fun () ->
            f.path ("black","none") <| fun () ->
                f.arc {semicircle with Radius=runtime} <| fun _ -> ()) |> ignore
        Assert.Throws<ArgumentException>(fun () ->
            f.path ("black","none") <| fun () ->
                f.line {StartPoint=position.Origin;EndPoint=position(Double.NaN,0.)} <| fun _ -> ()) |> ignore

    [<Fact>]
    let ``empty scopes emit nothing and paths on distinct figures are independent`` () =
        let document = render true <| fun f -> f.path ("black","none") <| fun () -> ()
        Assert.Empty(shapes "path" document)
        let first,second = figure(ignore),figure(ignore)
        first.path ("black","none") <| fun () ->
            first.arc semicircle <| fun (_,p2) ->
                second.path ("red","none") <| fun () ->
                    second.line {StartPoint=position(50.,60.);EndPoint=position(70.,80.)} <| fun _ -> ()
                first.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ -> ()
        Assert.Equal(-10.,first.Xmin)
        Assert.Equal(50.,second.Xmin)
