namespace Aqualis.Tests

open System
open System.Globalization
open System.IO
open System.Xml.Linq
open Xunit
open Aqualis

module FigureDrawingTests =
    let private render draw =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path,Some "figure.svg",HTML)
        context.html.figFixed(position(40.5,60.25),320.5,200.25) draw
        context.close()
        XDocument.Load(Path.Combine(output.Path,"figure.svg"))
    let private attribute name (e:XElement) = e.Attribute(XName.Get name).Value
    let private shapes name (document:XDocument) =
        document.Descendants() |> Seq.filter(fun e -> e.Name.LocalName=name) |> Seq.toArray

    [<Fact>]
    let ``fixed figure emits exact coordinates and calls its drawing callback once`` () =
        let mutable calls = 0
        let document = render <| fun f ->
            calls <- calls+1
            f.group (0.017927,3.5) <| fun () ->
                f.line Style.blank (position(753.248553,459.256588)) (position(-2.5,-8.25))
                f.rect(Style.blank,position(2.25,3.75),40.5,50.25)
        Assert.Equal(1,calls)
        Assert.Equal("0 0 320.5 200.25",attribute "viewBox" document.Root)
        Assert.Equal("none",attribute "preserveAspectRatio" document.Root)
        Assert.Equal("320.5px",attribute "width" document.Root)
        Assert.Equal("200.25px",attribute "height" document.Root)
        Assert.Equal("position:absolute;left:40.5px;top:60.25px;",attribute "style" document.Root)
        let line = (shapes "line" document).[0]
        Assert.Equal("753.248553",attribute "x1" line)
        Assert.Equal("-8.25",attribute "y2" line)
        let rect = (shapes "rect" document).[0]
        Assert.Equal("2.25",attribute "x" rect)
        Assert.Equal("40.5",attribute "width" rect)

    [<Fact>]
    let ``explicit viewBox preserves local coordinates and aspect ratio`` () =
        use output = new TemporaryDirectory()
        use context = new Aqualis(Some output.Path,Some "view.svg",HTML)
        context.html.figFixed(position.Origin,800.,400.,viewBox=(-10.,-20.,200.,100.),aspectRatio=SvgAspectRatio.Meet) <| fun f ->
            f.circle(Style.blank,position(0.,0.),3.5)
        context.close()
        let document = XDocument.Load(Path.Combine(output.Path,"view.svg"))
        Assert.Equal("-10 -20 200 100",attribute "viewBox" document.Root)
        Assert.Equal("xMidYMid meet",attribute "preserveAspectRatio" document.Root)
        Assert.Equal("0",attribute "cx" (shapes "ellipse" document).[0])

    [<Fact>]
    let ``legacy and new primitive calls coexist and IDs are escaped correctly`` () =
        let document = render <| fun f ->
            f.rect Style.blank (position(2.,3.)) 4 5
            f.rect(Style.blank,position(2.,3.),4.,5.,id="rectangle")
            f.ellipse Style.blank (position(10.,20.)) 3 2
            f.ellipse(Style.blank,position(10.,20.),3.,2.,id="ellipse")
            f.line(Style.blank,position(0.,0.),position(1.,1.),id="line\"<&")
            f.polygon(Style.blank,[position(1.,2.);position(3.,4.);position(5.,6.)],id="polygon")
            f.polyLine Style.blank [position(1.,2.);position(3.,4.)]
            f.polyline(Style.blank,[position(1.,2.);position(3.,4.)],id="polyline")
        for tag,keys in ["rect",["x";"y";"width";"height"];"ellipse",["cx";"cy";"rx";"ry"]] do
            let pair = shapes tag document
            for key in keys do Assert.Equal(attribute key pair.[0],attribute key pair.[1])
        Assert.Equal("line\"<&",attribute "id" (shapes "line" document).[0])
        let polylines = shapes "polyline" document
        Assert.Equal(attribute "points" polylines.[0],attribute "points" polylines.[1])

    [<Fact>]
    let ``numeric paths preserve commands flags and animation placeholders`` () =
        let document = render <| fun f ->
            f.path(Style.blank,[SvgPathCommand.MoveTo(position(1.25,2.5));
                               SvgPathCommand.LineTo(position(3.,4.));
                               SvgPathCommand.CubicTo(position(5.,6.),position(7.,8.),position(9.,10.));
                               SvgPathCommand.QuadraticTo(position(11.,12.),position(13.,14.));
                               SvgPathCommand.ArcTo(15.,16.,30.,true,false,position(17.,18.));SvgPathCommand.Close],id="arc")
            f.path(Style[{Key="visibility";Value="hidden"}],[],id="moving-arc")
        let paths = shapes "path" document
        Assert.Equal("M 1.25 2.5 L 3 4 C 5 6 7 8 9 10 Q 11 12 13 14 A 15 16 30 1 0 17 18 Z",attribute "d" paths.[0])
        Assert.Equal("moving-arc",attribute "id" paths.[1])
        Assert.Null(paths.[1].Attribute(XName.Get "d"))

    [<Fact>]
    let ``path bounds are explicit in measured figures`` () =
        let f = figure(fun _ -> ())
        let commands = [SvgPathCommand.MoveTo(position(0.,0.));SvgPathCommand.LineTo(position(1.,1.))]
        Assert.Throws<ArgumentException>(fun () -> f.path(Style.blank,commands)) |> ignore
        f.group (100.,200.) <| fun () ->
            f.path(Style.blank,commands,bounds={Left=0.;Top=0.;Right=10.;Bottom=20.})
        Assert.Equal(100.,f.Xmin)
        Assert.Equal(110.,f.Xmax)
        Assert.Equal(200.,f.Ymin)
        Assert.Equal(220.,f.Ymax)

    [<Fact>]
    let ``grid shares boundaries and curve samples include both endpoints`` () =
        let mutable evaluations = 0
        let document = render <| fun f ->
            f.grid(Style.blank,position(10.,20.),2,3,2.5,4.25)
            f.curve(Style.blank,2.,-2.,4,(fun t -> evaluations<-evaluations+1;position(t,t*t)),id="curve")
        Assert.Equal(7,(shapes "line" document).Length)
        let curve = (shapes "polyline" document).[0]
        Assert.Equal(5,evaluations)
        Assert.Equal("2,4 1,1 0,0 -1,1 -2,4",attribute "points" curve)
        let last = (shapes "line" document).[6]
        Assert.Equal("32.75",attribute "y1" last)

    [<Fact>]
    let ``fractional stroke lengths use invariant decimals`` () =
        let previous = CultureInfo.CurrentCulture
        try
            CultureInfo.CurrentCulture <- CultureInfo "fr-FR"
            Assert.Equal("stroke-dasharray: 1.25 2.5",(Style[stroke.dasharrayFloat [1.25;2.5]]).code0)
            Assert.Equal("stroke-dasharray: none",(Style[stroke.dasharrayFloat []]).code0)
        finally
            CultureInfo.CurrentCulture <- previous

    [<Theory>]
    [<InlineData(0.,20.)>]
    [<InlineData(20.,-1.)>]
    [<InlineData(Double.NaN,20.)>]
    let ``invalid fixed viewports do not execute content`` width height =
        use context = Aqualis.BlankWriter HTML
        let mutable called = false
        Assert.Throws<ArgumentException>(fun () -> context.html.figFixed(position.Origin,width,height) (fun _ -> called<-true)) |> ignore
        Assert.False(called)
