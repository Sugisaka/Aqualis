//
// Copyright (c) 2026 Jun-ichiro Sugisaka
//
// This software is released under the MIT License.
// http://opensource.org/licenses/mit-license.php
//
namespace Aqualis

open System

/// Static path segment records, separate from the existing animated Arc and Line types.
module FigurePath =
    /// Circular arc with a two-dimensional center and constant numeric expressions in radians.
    type Arc =
        { Center: position
          Radius: double0
          StartAngle: double0
          EndAngle: double0 }

    /// Straight segment with explicit endpoints in figure coordinates.
    type Line =
        { StartPoint: position
          EndPoint: position }

/// Adds record-based segments whose callbacks receive the segment's own start and end positions.
[<AutoOpen>]
module FigurePathExtensions =
    let private number name (value:double0) =
        if obj.ReferenceEquals(value,null) then nullArg name
        match value.Expr.simp with
        | Dbl n when Double.IsFinite n -> n
        | _ -> invalidArg name "Static SVG path segments require finite constant numeric expressions."

    type figure with
        /// Appends a counterclockwise arc to the current path, then invokes the callback with its endpoints.
        /// Radius and angles must simplify to finite constants. Angles are radians, with pi/2 pointing up.
        member this.arc(info:FigurePath.Arc) = fun (code:position*position -> unit) ->
            let radius = number "Radius" info.Radius
            let startAngle = number "StartAngle" info.StartAngle
            let endAngle = number "EndAngle" info.EndAngle
            let endpoints = this.appendPathArc(info.Center,radius,startAngle,endAngle)
            code endpoints

        /// Appends a straight segment to the current path, then invokes the callback with its endpoints.
        member this.line(info:FigurePath.Line) = fun (code:position*position -> unit) ->
            let endpoints = this.appendPathLine(info.StartPoint,info.EndPoint)
            code endpoints
