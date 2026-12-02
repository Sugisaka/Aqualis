#if RELEASE
#r "../../bin/Release/net10.0/Aqualis.dll"
#else
#r "../../bin/Debug/net10.0/Aqualis.dll"
#endif

open System.IO
open Aqualis

let output = Path.GetFullPath(fsi.CommandLineArgs[1])
let view = { sX = 100; sY = 100; mX = 0; mY = 0; backgroundColor = "#ffffff" }
let audio = { Subtitle = ""; Script = ""; AudioFileNumber = None; AudioSourceNumber = None }

fixedPage output "animation-runtime" "Animation runtime regression" 640 480 None <| fun ctx ->
    for page in 1..5 do
        ctx.page [] (audio, None, "#000000") <| fun p ->
            let draw (figure:FigureAnimation, _) =
                let line = figure.animationLine Style.blank
                let frame _ =
                    line.P {
                        Start = { X = (fun t -> t); Y = fun _ -> D 0 }
                        End = { X = (fun t -> t); Y = fun _ -> D 10 } }
                let setting = { FrameTime = 10; FrameNumber = 3 }
                if page = 3 then
                    figure.seq setting frame
                    figure.seq setting frame
                else
                    figure.loop setting frame
            match page with
            | 1 | 5 -> ctx.animationAuto view p draw
            | 3 | 4 -> ctx.animationManual view p (0, 0) draw
            | _ -> ()
