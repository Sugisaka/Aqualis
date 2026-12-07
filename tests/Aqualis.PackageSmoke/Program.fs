open System
open System.IO
open Aqualis
open Aqualis.FigurePath

[<EntryPoint>]
let main _ =
    let expectedVersion = "188.1.5"
    let outputDirectory =
        Path.Combine(Path.GetTempPath(), "aqualis-package-smoke-" + Guid.NewGuid().ToString("N"))

    Directory.CreateDirectory(outputDirectory) |> ignore

    try
        if Aqualis.Version <> expectedVersion then
            failwithf "Expected Aqualis %s, but loaded %s." expectedVersion Aqualis.Version

        Compile [Python] outputDirectory "nuget_smoke" "1.0.0" <| fun context ->
            context.print.s "Aqualis NuGet package works"

        let generatedPath = Path.Combine(outputDirectory, "nuget_smoke.py")
        if not (File.Exists generatedPath) then
            failwithf "Generated Python file was not found: %s" generatedPath

        let generatedCode = File.ReadAllText generatedPath
        if not (generatedCode.Contains("Aqualis NuGet package works", StringComparison.Ordinal)) then
            failwith "The generated Python file does not contain the expected output."

        Compile [HTML] outputDirectory "nuget_figures" "1.0.0" <| fun context ->
            context.html.figFixed(position(40.5,80.25),320.,200.) <| fun f ->
                let pen = Style[stroke.color "#2463ad";stroke.width 1.5;fill.color "none"]
                f.group (2.5,3.25) <| fun () ->
                    f.pixelGrid(position(10.,20.),12.5,[[0;128];[255;64]])
                    f.rect(pen,position(70.,20.),10.5,20.25,id="fractional-rectangle")
                    f.circle(pen,position(110.,40.),4.5)
                    f.polyline(pen,[position(10.,80.);position(40.,90.)])
                    f.path(pen,[SvgPathCommand.MoveTo(position(150.,20.));
                                SvgPathCommand.LineTo(position(170.,40.))],id="numeric-path")
                    f.path ("#2463ad","none") <| fun () ->
                        f.arc {Center=position(150.,100.);Radius=D 10.;StartAngle=D 0.;EndAngle=asm.pi} <| fun (_,p2) ->
                            f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun _ -> f.close()
                    let projection = {DirX=30.;DirY=150.;DirZ=90.;ScaleX=1.;ScaleY=1.;ScaleZ=1.}
                    f.line3D(pen,(0.,0.,0.),(10.,0.,0.),projection,id="line-3d")
                    f.polygon3D(pen,[(0.,0.,0.);(10.,0.,0.);(0.,10.,0.)],projection,id="polygon-3d")
                    f.circle3D(pen,(10.,10.,10.),3.,projection,id="circle-3d")
                    f.circle3Dxy(pen,(10.,10.,10.),3.,16,projection,id="circle-xy")
                    f.circle3Dyz(pen,(10.,10.,10.),3.,16,projection,id="circle-yz")
                    f.circle3Dzx(pen,(10.,10.,10.),3.,16,projection,id="circle-zx")

        let generatedHtml = File.ReadAllText(Path.Combine(outputDirectory,"nuget_figures.html"))
        for expected in ["translate(2.5,3.25)"; "#808080"; "width=\"12.5\"";
                         "id=\"fractional-rectangle\""; "rx=\"4.5\"";
                         "id=\"numeric-path\""; "d=\"M 150 20 L 170 40\"";
                         "d=\"M 160 100 A 10 10 0 0 0 140 100 L 141 100 Z\"";
                         "id=\"line-3d\""; "id=\"polygon-3d\""; "id=\"circle-3d\"";
                         "id=\"circle-xy\""; "id=\"circle-yz\""; "id=\"circle-zx\""] do
            if not (generatedHtml.Contains(expected,StringComparison.Ordinal)) then
                failwithf "Packaged figure API output is missing %s." expected

        printfn "Aqualis %s installed from the package and generated Python and fixed-coordinate SVG successfully." Aqualis.Version
        0
    finally
        Directory.Delete(outputDirectory, true)
