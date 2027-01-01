// 
// Copyright (c) 2026 Jun-ichiro Sugisaka
// 
// This software is released under the MIT License.
// http://opensource.org/licenses/mit-license.php
// 
namespace Aqualis
    
    /// Adds a Japanese spoken-text rendering of supported expressions.
    [<AutoOpen>]
    module exprEvalT =
        
        open System
        
        open System.Text.RegularExpressions

        // Var may denote an indexed symbol or a named function such as f(t_n).
        // Only interpret notation in symbol names, never in the surrounding prose.
        let private letters =
            "エー ビー シー ディー イー エフ ジー エイチ アイ ジェイ ケー エル エム エヌ オー ピー キュー アール エス ティー ユー ブイ ダブリュー エックス ワイ ゼット".Split(' ')

        let private units =
            Map.ofList [
                @"\mathrm{mm}","ミリメートル"; @"\mathrm{m}","メートル"
                @"\mu\mathrm{m}","マイクロメートル"; @"\mathrm{kHz}","キロヘルツ"
            ]

        let private symbols =
            Map.ofList [
                @"\alpha","アルファ"; @"\beta","ベータ"; @"\delta","デルタ"
                @"\Delta","デルタ"; @"\eta","イータ"; @"\theta","シータ"
                @"\lambda","ラムダ"; @"\mu","ミュー"; @"\nu","ニュー"
                @"\xi","クサイ"; @"\pi","パイ"; @"\tau","タウ"; @"\phi","ファイ"
                @"\varepsilon","イプシロン"; @"\omega","オメガ"; @"\Omega","大文字オメガ"
                @"\infty","無限大"; @"\nabla","ナブラ"; @"\sin","サイン"; @"\cos","コサイン"
                @"\vec","ベクトル"; @"\overline","線分"; @"\times","掛ける"
                @"\left",""; @"\right",""; @"\text{-}","、"
                @"\log_2","2を底とするログ"
                @"\mathbf",""; @"\mathrm",""; @"\mathcal",""; @"\text",""; @"\,",""
                "_","下付き"; "'","プライム"; "+","プラス"; "-","マイナス"
                "=","イコール"; ",","、"; "(","かっこ"; ")","かっこ閉じ"
                "{",""; "}",""
            ]
            |> Map.fold (fun acc key word -> Map.add key word acc) units

        let private spokenName (name:string) =
            Regex.Replace(name, @"\\mu\\mathrm\{m\}|\\mathrm\{(?:mm|m|kHz)\}|\\text\{-\}|\\log_2(?!\d)|\\[a-zA-Z]+|\\,|[^\s]", fun m ->
                match Map.tryFind m.Value symbols with
                | Some word -> word
                | None when Char.IsAsciiLetter m.Value[0] && m.Length = 1 ->
                    let prefix = if Char.IsUpper m.Value[0] then "大文字" else ""
                    prefix + letters[int (Char.ToUpperInvariant m.Value[0]) - int 'A']
                | None -> m.Value)

        type expr with
            
            /// Renders supported arithmetic and comparisons as Japanese spoken
            /// text; returns an empty string for unsupported expression forms.
            member this.evalT() =
                let grouped (x:expr) = "かっこ" + x.evalT() + "かっこ閉じ"
                let factor (x:expr) =
                    match x with
                    | Add _ | Sub _ | Div _ | Inv _ -> grouped x
                    | _ -> x.evalT()
                let argument (x:expr) =
                    match x with
                    | Mul _ | Pow _ -> grouped x
                    | _ -> factor x
                match this with
                |Int x -> x.ToString(Globalization.CultureInfo.InvariantCulture).Replace("-", "マイナス")
                |Dbl x -> x.ToString(Globalization.CultureInfo.InvariantCulture).Replace("-", "マイナス")
                |Var(_,x,_) ->
                    spokenName x
                |Inv(_,x) -> "マイナス" + factor x
                |Eq(x,y) ->
                    x.evalT() + "イコール" + y.evalT()
                |NEq(x,y) ->
                    x.evalT() + "ノットイコール" + y.evalT()
                |Greater(x,y) ->
                    x.evalT() + "大なり" + y.evalT()
                |Less(x,y) ->
                    x.evalT() + "小なり" + y.evalT()
                |GreaterEq(x,y) ->
                    x.evalT() + "大なりイコール" + y.evalT()
                |LessEq(x,y) ->
                    x.evalT() + "小なりイコール" + y.evalT()
                |Mul(_,x,Var(_,unitName,_)) when units.ContainsKey unitName ->
                    factor x + units[unitName]
                |Mul(_,x,y) ->
                    factor x + "掛ける" + factor y
                |Div(_,x,y) -> 
                    factor y + "分の" + factor x
                |Add(_,x,y) -> 
                    x.evalT() + "プラス" + y.evalT() 
                |Sub(_,x,y) -> 
                    x.evalT() + "マイナス" + factor y
                |Pow(_,x,y) ->
                    argument x + "の" + y.evalT() + "乗"
                |Sin(_,x) -> 
                    "サイン" + argument x
                |Cos(_,x) -> 
                    "コサイン" + argument x
                |Tan(_,x) -> 
                    "タンジェント" + argument x
                |Exp(_,x) ->
                    "エクスポネンシャル" + argument x
                |Log(_,x) -> 
                    "ログ" + x.evalT()
                |Log10(_,x) -> 
                    "ログ10底の" + x.evalT()
                |Asin(_,x) -> 
                    "アークサイン" + x.evalT()
                |Acos(_,x) -> 
                    "アークコサイン" + x.evalT()
                |Atan(_,x) -> 
                    "アークタンジェント" + x.evalT()
                |Atan2(x,y) -> 
                    "アークタンジェント" + (y/x).evalT()
                |Sqrt(_,x) -> 
                    "ルート" + x.evalT()
                |Abs(_,x) -> 
                    "絶対値" + x.evalT()
                |_ -> ""
