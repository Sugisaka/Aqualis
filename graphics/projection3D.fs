//
// Copyright (c) 2026 Jun-ichiro Sugisaka
//
// This software is released under the MIT License.
// http://opensource.org/licenses/mit-license.php
//
namespace Aqualis

open System

/// Projection angles in degrees and axis scales for drawing three-dimensional geometry.
type Setting3D = {DirX:double; DirY:double; DirZ:double; ScaleX:double; ScaleY:double; ScaleZ:double;}

/// Builds the linear projection used by gensvg, with SVG's downward-positive vertical axis.
module internal SvgProjection3D =
    let projector (settings:Setting3D) =
        if obj.ReferenceEquals(settings,null) then nullArg "settings"
        if not (List.forall Double.IsFinite [settings.DirX;settings.DirY;settings.DirZ;settings.ScaleX;settings.ScaleY;settings.ScaleZ]) then
            invalidArg "settings" "Projection angles and axis scales must be finite."
        let axis direction scale =
            let angle = direction % 360.
            let angle = if angle<0. then angle+360. else angle
            let cx,cy =
                if angle=0. then 1.,0.
                elif angle=90. then 0.,1.
                elif angle=180. then -1.,0.
                elif angle=270. then 0.,-1.
                else cos(angle*Math.PI/180.),sin(angle*Math.PI/180.)
            scale*cx,scale*cy
        let xx,xy = axis settings.DirX settings.ScaleX
        let yx,yy = axis settings.DirY settings.ScaleY
        let zx,zy = axis settings.DirZ settings.ScaleZ
        fun (x:float,y:float,z:float) ->
            if not (List.forall Double.IsFinite [x;y;z]) then
                invalidArg "point" "Three-dimensional coordinates must be finite."
            let px = xx*x+yx*y+zx*z
            let py = -(xy*x+yy*y+zy*z)
            if not (Double.IsFinite px && Double.IsFinite py) then
                invalidArg "point" "Projected coordinates must be finite."
            px,py
