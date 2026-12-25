# Aqualis

- [必要な準備](#必要な準備)
- [ソースファイルの実行](#ソースファイルの実行)
- [プリアンブル部](#プリアンブル部)
- [各種設定](#各種設定)
- [コメント文](#コメント文)
- [変数の定義と代入](#変数の定義と代入)
- [画面出力](#画面出力)
- [四則演算](#四則演算)
- [Aqualis数学関数](#Aqualis数学関数)
- [配列](#配列)
- [条件分岐](#条件分岐)
- [反復処理](#反復処理)
- [式と関数](#式と関数)
- [ファイル入出力](#ファイル入出力)
- [線形代数演算](#線形代数演算)
- [OpenMP](#OpenMP)
- [OpenACC](#OpenACC)
- [クラス定義例](#クラス定義例)
- [シンボリック微分](#シンボリック微分)
- [生成結果と診断情報](#生成結果と診断情報)
- [高度な数値計算](#高度な数値計算)
- [データの可視化](#データの可視化)
- [Webコンテンツの生成](#webコンテンツの生成)

## 必要な準備

[トップへ戻る](#aqualis)

- .NET 10 SDKをインストールする。F#スクリプトの実行には、SDKに含まれるF#コンパイラとF# Interactive（`dotnet fsi`）が必要。Visual StudioまたはBuild Tools for Visual Studioを使用する場合は、「F#デスクトップ言語のサポート」も選択する。
- 初回実行時にAqualisパッケージを取得できるよう、NuGet.orgに接続できる環境を用意する。以下のコード例では`#r "nuget: Aqualis, 188.1.7"`を使用する。
- 生成したソースコードをコンパイル・実行する場合は、対象言語のコンパイラや実行環境、必要なライブラリを別途用意する。

## ソースファイルの実行
[トップへ戻る](#aqualis)
F#スクリプトファイル（拡張子：`.fsx`）を実行すると、`Compile`で選択した言語に応じてソースコードや文書が出力先フォルダに生成される。FortranとC99では、それぞれ`.f90`または`.c`のソースファイルと、コンパイル・実行用のシェルスクリプトも生成される。`Numeric`は直接計算するモードで、ソースファイルは生成しない。出力先フォルダは実行前に作成しておく。

## プリアンブル部 
[トップへ戻る](#aqualis)

fsxファイルの冒頭部分は毎回以下のように書く
```fsharp
//#############################################################################
// project title
let projectname = "template"
let version = "1.0.0"
//#############################################################################
 
let outputdir = @"C:\home\work"

#r "nuget: Aqualis, 188.1.7"
 
open Aqualis
 
Compile [Fortran] outputdir projectname version <| fun ctx ->
    (コード本体)
```

- 2行目：このプログラムの説明を書く。複数行になっても良いが、各行の先頭に半角「`//`」を記入
- 3行目：プロジェクト名を「`""`」の間に書く。半角のアルファベットと数字、アンダースコアが使用可能
- 4行目：生成プロジェクトのバージョン番号。Aqualisパッケージのバージョンとは別で、任意の文字列を指定可能
- 7行目：ソースファイルの出力先フォルダ。
- 9行目：NuGetからAqualis 188.1.7を読み込む。
- 11行目：Aqualisを使用可能にする
- 13行目：出力ソースファイルの言語を`[]`の中に指定。セミコロン`;`で区切って複数指定することもできる。以下の言語を指定可能
  - Fortran
  - C99
  - Python
  - LaTeX
  - HTML
  - HTMLSequenceDiagram
  - JavaScript
  - PHP
  - Numeric（ソースファイルを生成せず直接計算）
- 選択した言語で未対応の操作はエラーとなる。`HTML`と`HTMLSequenceDiagram`は同じ出力ファイルを使用するため、同時には指定できない。
- 13行目：`ctx`はコード生成に使用するコンテキスト。他の名称に変更してもよい。

以下のコードでは、「`ctx.print.s "aaa"`」と「`ctx.print.s "bbb"`」がFortranのコードに変換される。「`ctx.print.s "ccc"`」はインデントが戻っているので出力の対象外となる。
```fsharp
Compile [Fortran] outputdir projectname version <| fun ctx ->
    ctx.print.s "aaa"
    ctx.print.s "bbb"
ctx.print.s "ccc"
```

## 各種設定
[トップへ戻る](#aqualis)

### デバッグモード

以下の行を記述すると、以降の処理がデバッグモードになる。デバッグモードでは、配列のインデックス範囲や配列サイズなどを実行時にチェックするコードが生成される。

```fsharp
ctx.Setting.DebugMode ON
```

デバッグモードから通常モードに戻る際は以下のように記述する。

```fsharp
ctx.Setting.DebugMode OFF
```

### 数値の文字列変換設定

```fsharp
ctx.Setting.IntToStringFormat 8
```

と書くと、整数値を文字列へ変換する際のフィールド幅が8文字になる。初期値は12文字である。この設定は画面出力、テキストファイル出力、整数値を含むファイル名などに使用される。

```fsharp
ctx.Setting.DoubleToStringFormat (27,17)
```

と書くと、倍精度浮動小数点値を文字列へ変換する際のフィールド幅が27文字、小数部の桁数が17桁になる。初期値も`(27,17)`である。この設定は画面出力やテキストファイル入出力などに使用される。

### コンパイルオプション

生成されたソースファイルのコンパイル時に使用するオプションを追加できる。以下は最適化オプション`-O2`を追加する例である。引数には先頭のハイフンを含めない。

```fsharp
ctx.Setting.Option "O2"
```

## コメント文
[トップへ戻る](#aqualis)

- コメント
  - テキストを「`(*`」、「`*)`」で囲む。複数行に渡っても良い。
- 行コメント
  - 「`//`」より右側の文字から改行するまでコメント文となる

### 出力ソースファイル上のコメント

`ctx.group.comment`を使用して記述したコメント文は生成されるソースファイルにも反映される。
```fsharp
ctx.group.comment "このコメントは生成コードにも出力される"
```

### ドキュメントコメント

F#と同じドキュメントコメントを使用可能（生成されるソースコードには反映されない）

### コマンドのコメント化

コード生成の一部を条件に応じて無効化する場合は、`ctx.group.whenEnabled`を使用する。次の例では内部の処理は生成されない。
```fsharp
ctx.group.whenEnabled false <| fun () ->
    ctx.print.s "この行は生成されない"
```


以降では、Aqualisのコンテキスト名（`Compile`関数で指定）を`ctx`として説明する。

## 変数の定義と代入
[トップへ戻る](#aqualis)
変数の宣言と値の代入の仕方は以下のように書く。

```fsharp
ctx.ch.i <| fun x ->
```
`i`の部分は変数の型、`x`は変数名を表わす。
次の行からはインデント(字下げ)を行い、インデントが戻るまでの間、`x`が使用可能となる。
変数の型には以下のようなものがある。

生成先のコードで変数名を指定したいときは`ctx.ch.I`、`ctx.ch.D`、`ctx.ch.Z`を使用する。以下の例では、生成先のソースコードで変数`x`が`aaa`という名前で生成される。すでに同名の変数があるなど、変数を生成できないときの変数名は自動で設定される。
```fsharp
ctx.ch.I "aaa" <| fun x ->
```

|指定子|Aqualisの型名|変数の型|
|-----|-----|-----|
|i|int0|整数|
|d|double0|倍精度浮動小数点型|
|z|complex0|複素数型（倍精度）|
|I|int0|整数|
|D|double0|倍精度浮動小数点型|
|Z|complex0|複素数型（倍精度）|

変数への代入は、`<==`を使用する
```fsharp
ctx.ch.i <| fun x ->
    x <== 1
```

let束縛を用いると定数を定義できる。以下の`a`はint型、`b`はdouble型。
定数には代入できない。
```
let a = 1
let b = 1.234
```

整数型の変数に小数・複素数を代入しようとするとエラーとなる。倍精度小数点型の変数に整数を代入するのは問題ない。
同様に、倍精度浮動小数点型の変数に複素数を代入することはできない。

変数の使用可能範囲は`ctx.ch`の次の行からインデントが戻るまでとなる。以下のコードでは、「`x<==3`」の行でインデントが戻っているため、変数`x`を使用できない。

エラーあり：
```fsharp
ctx.ch.i <| fun x ->
    x <== 1
    x <== 2
x <== 3 //ここでxは使用できない
```
修正後：
```fsharp
ctx.ch.i <| fun x ->
    x <== 1
    x <== 2
    x <== 3
```

変数を複数定義する場合は以下のようにする。
```fsharp
ctx.ch.i <| fun x ->
    ctx.ch.i <| fun y ->
        x <== 1
        y <== 2
```
3～4行目は「`ctx.ch.i <| fun x ->`」と「`ctx.ch.i <| fun y ->`」の中にあるため、`x`と`y`が両方使用できる。
以下の例では、2行目から3行目にかけてインデントが戻っており、3行目以降は変数`x`を使用できない。
```fsharp
ctx.ch.i <| fun x ->
    x <== 1
ctx.ch.i <| fun y ->
    x <== 1　//ここでxは使用できない
    y <== 2
```
以下は同じ変数が複数定義されているが、2、5行目は1行目で定義された`x`、4行目は3行目で定義された`x`を参照することになる
```fsharp
ctx.ch.i <| fun x ->
    x <== 1
    ctx.ch.i <| fun x ->
        x <== 2
    ctx.print.t x
```
複数の変数を宣言していくと、インデントが急速に深くなって読みにくくなる。そのため、複数の変数を同時に定義できる関数が用意されている。
```fsharp
ctx.ch.ii <| fun (x,y) ->
    x <== 1
    y <== 2
```
「`ii`」は、整数型2個を表わす。最大4個まで指定可能
```fsharp
ctx.ch.iiii <| fun (x,y,z,w) ->
    x <== 1
    y <== 2
    z <== 3
    w <== 4
```
異なる型が混在していても良い。以下の例では、`x`が整数型、`y`と`z`が浮動小数点型、`w`が複素数型になる。
```fsharp
ctx.ch.iddz <| fun (x,y,z,w) ->
    x <== 1
    y <== 2.0
    z <== 3.0
    w <== 4.0+asm.uj*5.0
```
指定子の順番はi(整数)→d(実数)→z(複素数)の順に限られる。（「`ctx.ch.iiz`」は可能だが「`ctx.ch.izi`」「`ctx.ch.zid`」は不可）

### 複素数

例えば、変数`x`に 5 - 3jを代入する式は以下のようになる。

```fsharp
w <== 5.0-asm.uj*3.0
```
「`asm.uj`」は虚数単位を表わす。複素数型の変数については、''変数名.プロパティ''でいくつかの値が参照できる

|プロパティ|内容|
|--|--|
|abs|絶対値|
|re|実部|
|im|虚部|
|pha|偏角|
|pow|絶対値の2乗|

例えば、変数`a`に`x`の絶対値の2乗を代入する式は以下のようになる。
```fsharp
a <== x.pow
```

## 画面出力
[トップへ戻る](#aqualis)

`print`を用いて画面に文字や変数の値を出力できる。単純な文字列を表示する場合は以下のように書く。
```fsharp
ctx.print.s "Hello World!"
```
変数の値を表示する場合は以下のように書く。
```fsharp
ctx.print.t x
```
2個以上の変数、または文字列と変数の組み合わせを出力する場合は`++`演算子を用いて以下のように書く。
```
ctx.print.tt <| "aaa"++a++"bbb"++b
```

## 四則演算 
[トップへ戻る](#aqualis)

加算
```fsharp
z <== x + y
```
減算
```fsharp
z <== x - y
```
乗算
```fsharp
z <== x * y
```
除算（`x`と`y`が`int`、`double`のいずれであっても、`z`は浮動小数点型になる）
```fsharp
z <== x / y
```
除算(`x`と`y`は整数。`z`は小数点以下を切り捨てて整数型となる)
```fsharp
z <== x ./ y
```
剰余
```fsharp
z <== x % y
```
符号反転
```fsharp
z <== -x
```

## Aqualis数学関数

以下の数学関数が定義されている

|表記例|意味|
|--|--|
|`asm.uj`|虚数単位|
|`asm.pi`|円周率|
|`asm.abs(x)`|変数xの絶対値|
|`asm.pow(x,y)`|変数xのy乗|
|`asm.exp(x)`|指数関数|
|`asm.conj(x)`|変数xの共役複素数|
|`asm.sin(x)`|正弦関数|
|`asm.cos(x)`|余弦関数|
|`asm.tan(x)`|正接関数|
|`asm.asin(x)`|逆正弦関数|
|`asm.acos(x)`|逆余弦関数|
|`asm.atan(x)`|逆正接関数($-\pi/2$～$\pi/2$の範囲で出力)|
|`asm.atan2(y,x)`|$y/x$の逆正接関数($-\pi$～$\pi$の範囲で出力)|
|`asm.log(x)`|自然対数|
|`asm.log10(x)`|常用対数|
|`asm.sqrt(x)`|平方根|
|`asm.floor(x)`|変数xの小数点以下切り捨て|
|`asm.ceil(x)`|変数xの小数点以下切り上げ|
|`asm.toint(x)`|浮動小数点型を整数型に変換|
|`asm.todouble(x)`|整数型を浮動小数点型に変換|

### ハンケル関数

#### 第2種0次ハンケル関数

$H^{(2)}_0(x)$を計算。関数の値は`h`に保存されている

```fsharp
asm.besselh0 x <| fun h ->
    ctx.print.t h
```

#### 第2種1次ハンケル関数

$H^{(2)}_1(x)$を計算。関数の値は`h`に保存されている

```fsharp
asm.besselh1 x <| fun h ->
    ctx.print.t h
```

## 配列
[トップへ戻る](#aqualis)

1～3次元配列を指定可能。Aqualis上での型名は、例えば整数型1次元配列の場合`int1`、複素数型3次元配列の場合`complex3`となる。

### 1次元配列

1次元配列は次のコードで配列を生成することができる。`i`は変数の型(他に`d`、`z`が指定可)、1は配列の次元、5が要素数、aが変数名になっている。上のコードでは「1次元で要素数が5の配列」を生成することができる。
```fsharp
ctx.ch.i1 5 <| fun a ->
```
以下のように、要素数が未定の配列を宣言し、後から要素数を指定しても良い。
```fsharp
ctx.ch.i01 <| fun a ->
    a.allocate(5)
    a.deallocate()
```
`allocate`関数の引数は要素数を表わし、必要なメモリを確保する関数。
`deallocate`は確保したメモリを解放する関数。
`deallocate`の後は要素数が0となり、再び`allocate`関数でメモリを確保するまで配列を使用できなくなる。

- 以下は配列の変数名を「a」とした場合の例
  - 要素数は整数値、int型、int0型のいずれかで指定する
  - a.clear()で要素の値をすべて0に初期化する（配列以外の変数にも使用可能）
  - 配列の要素は角括弧で指定する。Aqualis上の要素インデックスは0から始まり、要素数が`a.size1`なら有効範囲は`0`～`a.size1-1`となる。Fortranの生成コードでは、Aqualisが添字を1始まりに変換する。範囲外アクセスを避けるため、必要に応じてデバッグモードの境界チェックも利用する
  - `a.size1`で配列の要素数を参照できる

```fsharp
ctx.ch.i1 5 <| fun a ->
    //配列aの先頭要素に5を代入
    a[0] <== 5
    //配列aの第2要素に10を代入
    a[1] <== 10
    //配列aの最終要素に10を代入
    a[a.size1-1] <== 10
    //以下はエラー
    a[5] <== 10
    a[-1] <== 10
```

### 2次元配列

2次元配列は、同じ型の変数が縦横に2次元的に並んでいるイメージ。画像や平面上の電界分布等を表わすのによく使われる
次のコードで2次元配列を生成できる。
```fsharp
ctx.ch.i2 (3,5) <| fun a ->
```
- 全要素を0で初期化するときは`a.clear()`と記述する
- 配列の要素にアクセスするときは「`a[1,2]`」のように入力する。
- 配列aの第1インデックスの要素数は`a.size1`、第2インデックスの要素数は`a.size2`で参照できる。

### 3次元配列

次のコードで3次元配列を生成できる。
```fsharp
ctx.ch.i3 (3,4,5) <| fun a ->
```

### 部分配列

3個の配列`x`,`y`,`z`に対して、以下の要素同士の四則演算、代入式
```fsharp
ctx.iter.num z.size1 <| fun i ->
    z[i] <== x[i] - y[i]
```
は次のように書ける（2、3次元配列も同様）
```fsharp
z <== x - y
```
全要素でなく、要素の範囲を指定することもできる。1次元配列の第1～3要素のみ演算する場合は、
```fsharp
z[(1,3)] <== x[(1,3)] - y[(1,3)]
```
とする。`()`は先頭から末尾までのすべての要素を表す。例えば、2次元配列の第4列の全要素を演算する場合は
```fsharp
z[(),4] <== x[(),4] - y[(),4]
```
とする。

## 条件分岐
[トップへ戻る](#aqualis)

基本的に3種類の書き方がある

### パターン1
"条件1"を満たすとき、"コード1"を実行
```fsharp
ctx.br.if1 (条件1) <| fun () ->
    (コード1)
```

### パターン2
"条件1"を満たすとき、"コード1"を実行。"条件1"を満たさないときは、"コード2"を実行
```fsharp
ctx.br.if2 (条件1)
<| fun () ->
    (コード1)
<| fun () ->
    (コード2)
```

### パターン3
"条件1"を満たすとき、"コード1"を実行。"条件1"を満たさず"条件2"を満たすときは、"コード2"を実行。"条件1"、"条件2"を満たさず"条件3"を満たすとき、"コード3"を実行。
```fsharp
ctx.br.branch <| fun b ->
    b.IF (条件1) <| fun () ->
        (コード1)
    b.IF (条件2) <| fun () ->
        (コード2)
    b.IF (条件3) <| fun () ->
        (コード3)
```
"条件1"を満たすとき、"コード1"を実行。"条件1"を満たさず"条件2"を満たすときは、"コード2"を実行。"条件1"、"条件2"を満たさず"条件3"を満たすとき、"コード3"を実行。"条件1"、"条件2"、"条件3"のいずれも満たさないとき、コード4を実行
```fsharp
ctx.br.branch <| fun b ->
    b.IF (条件1) <| fun () ->
        (コード1)
    b.IF (条件2) <| fun () ->
        (コード2)
    b.IF (条件3) <| fun () ->
        (コード3)
    b.EL <| fun () ->
        (コード4)
```
この`b.IF`はいくつでも記述して分岐することができる。条件分岐の中に別の分岐を入れる場合は以下のようにする。
```fsharp
ctx.br.branch <| fun b1 ->
    b1.IF (条件1A) <| fun () ->
        (コード1A)
    b1.IF (条件2) <| fun () ->
        ctx.br.branch <| fun b2 ->
            b2.IF (条件2A) <| fun () ->
                (コード2A)
            b2.IF (条件2B) <| fun () ->
                (コード2B)
    b1.IF (条件1B) <| fun () ->
        (コード1B)
    b1.EL <| fun () ->
        (コード1C)
```

### 条件式

比較演算子

|条件式|説明|
|--|--|
|`x.>y`|`x`が`y`より大きいとき真|
|`x.<y`|`x`が`y`より小さいとき真|
|`x.>=y`|`x`が`y`以上のとき真|
|`x.<=y`|`x`が`y`以下のとき真|
|`x.=y`|`x`と`y`が等しいとき真|
|`x.=/y`|`x`と`y`が等しくないとき真|

複数の条件式を組み合わせてもよい。`x.<y`と`y.<z`を同時に満たすとき真となる式は
```fsharp
And [x.<y; y.<z]
```
または以下のようにも書ける。
```fsharp
x.<y.<z
```

`x.<y`と`y.<z`の少なくともいずれかを満たすとき真
```fsharp
Or [x.<y; y.<z]
```

## 反復処理 
[トップへ戻る](#aqualis)

以下のコードで反復処理を指定する

`i`は整数型の変数で、`i`が1から10まで1ずつ増加しながら処理が繰り返し実行される。反復処理の対象はこのコードの次の行以降。反復処理の範囲はインデントで表わす。
```fsharp
ctx.iter.range (1, 10) <| fun i ->
```

以下の例では`aaa`が画面に10回表示される。「`ctx.print.s "bbb"`」の行はインデントが戻っているため10回の反復処理の後に1度だけ実行される
```fsharp
ctx.iter.range (0, 9) <| fun i ->
    ctx.print.s "aaa"
ctx.print.s "bbb"
```
以下の二つのコードは同じ動作になる。
```fsharp
ctx.iter.range (0, n-1) <| fun i ->
    ctx.print.t i
```
```fsharp
ctx.iter.num n <| fun i ->
    ctx.print.t i
```

以下のコードでは配列`a`の全要素に1を代入する
```fsharp
ctx.iter.range (0, a.size1-1) <| fun n ->
    a[n] <== 1
```
```fsharp
ctx.iter.num a.size1 <| fun n ->
    a[n] <== 1
```
配列の全要素にアクセスする場合など、反復処理の範囲が0から`a.size1-1`のような場合は以下のように記述できる。
```fsharp
a.foreach <| fun n ->
    a[n] <== n
```
反復処理の中に反復処理を記述することも可能。2次元配列の処理などで利用される。
```fsharp
ctx.iter.num 5 <| fun i ->
    ctx.iter.num 10 <| fun j ->
        ctx.print.tt <| i++j
```
2次元配列の全要素にアクセスする場合は以下のように記述できる。
```fsharp
a.foreach <| fun (i,j) ->
    a[i,j] <== i*j
```
2次元・3次元配列の `foreach` は、処理順に依存しない計算に使う。通常の配列では、Fortran・C99・JavaScript は第1添字、Python は最後の添字が最も速く変化する。コールバックには常に `(i,j)` または `(i,j,k)` の順で添字を渡す。順序を指定する場合は `ctx.iter.num` を入れ子にする。

`ctx.iter.loop`は無限ループ。`ex`はループを脱出する関数で、if式と組み合わせて使用される。`i`はループカウンタ
```fsharp
ctx.iter.loop <| fun (ex,i) ->
    ctx.print.s "aaa"
    x <== x - i*i
    ctx.br.if1 (i.>100) <| fun () ->
        ex() //ここでループ脱出
```
条件を満たす限り反復を繰り返す。
```fsharp
ctx.iter.whiledo (条件) <| fun ex ->
    (コード)
```

リストの各要素に対し処理を行う場合は`ctx.iter.list`を使用する。
```fsharp
ctx.iter.list [x;y;z] <| fun v ->
    ctx.print.t v
```
これは以下と同じ動作になる。
```fsharp
ctx.print.t x
ctx.print.t y
ctx.print.t z
```

## 式と関数
[トップへ戻る](#aqualis)

### let束縛

let式で定数や式、関数など様々なものを定義できる。

### 定数の定義

定数1を`x`とする
```fsharp
let x = 1
```
これは数値1にxというラベルを付けているようなもので、変数とは異なる。xに値を代入することはできない。

### 式の定義

加算の式「`y+z`」の値を`x`とする。
```fsharp
let x = y + z
```
`x`が示すものは`y`と`z`を足す数式であり、計算結果（特定の値）ではない。例えば、以下のコードで4行目の`print`では2が表示されるが、6行目は3が表示される。
```fsharp
y <== 1
z <== 1
let x = y + z
ctx.print.t x
y <== 2
ctx.print.t x
```

### 1変数関数

xに1を足す関数`f`は以下のように定義する。
```fsharp
let f(x) = x + 1
```
引数の括弧は省略可
```fsharp
let f x = x + 1
```
ただし、以下のように使用するとエラーが出る
```fsharp
let f x = x + 1
ctx.ch.ii <| fun (a,b) ->
    a <== 1
    b <== f a
    ctx.print.t b
```
引数に変数を指定する場合は、自動で型名を推定できないことがある。その場合は以下のように型を指定する。
```fsharp
let f (x:int0) = x + 1
ctx.ch.ii <| fun (a,b) ->
    a <== 1
    b <== f a
    ctx.print.t b
```

配列の先頭要素を返す関数は以下のようになる。
```fsharp
let f x = x[0]
```
この時もxが配列の変数であると判断できないため、エラーとなる。その場合は型を明示する必要がある。
```fsharp
let f (x:int1) = x[0]
```

### 多変数関数

2変数の関数は以下のように定義する。
```fsharp
//定義
let f(x:double0,y:double0) = x - y
//使い方
a <== f(b,c)
```
上の関数は一つのタプル`(x,y)`(2個の変数をコンマで区切って括弧でくくったもの)を受け取り、実質的には1変数関数である。2変数関数は以下のように定義する。
```fsharp
//定義
let f (x:double0) (y:double0) = x - y
//使い方
a <== f b c
```
関数定義のコードが長いときは改行してよい。以下のコード
```fsharp
//定義
let f (x:int0) (y:double0) = 3 * x - 4 * y
//使い方
w <== f p q
```
は、以下のように改行してよい。ただし、どこまでが関数定義の中身かインデントして示すようにする。
```fsharp
//定義
let f (x:int0) (y:double0) = 
    3 * x - 4 * y
//使い方
w <== f p q
```
関数定義の中にlet束縛など、他のコードを書くことも可能
```fsharp
//定義
let f (x:int0) (y:double0) = 
    let a = 3
    let b = 4
    a * x - b * y
//使い方
w <== f p q
```

以下の二つの関数は、引数の型が異なるだけで同じ処理を行っている。
```fsharp
let f(a:double0,b:int0) =
    a <== b + 1
let f(a:double0,b:double0) =
    a <== b + 1
```
以下のように一つの関数だけ定義しておくと、引数`b`に`int0`と`double0`の両方を指定できる。
```fsharp
let inline f(a:double0, b:#IReal0) =
    a <== b.ToDouble0 + 1
```
`IReal0`は実数を表すインターフェースである。したがって、引数`b`に`complex0`型の変数を指定するとエラーになる。

以下の三つの関数は、引数の型が異なるだけで同じ処理を行っている。
```fsharp
let f(a:complex0,b:int0) =
    a <== b + 1
let f(a:complex0,b:double0) =
    a <== b + 1
let f(a:complex0,b:complex0) =
    a <== b + 1
```
以下のように一つの関数だけ定義しておくと、引数`b`に`int0`、`double0`、`complex0`のいずれも指定できる。
```fsharp
let inline f(a:complex0, b:#INum0) =
    a <== b.ToComplex0 + 1
```
`INum0`は数値を表すインターフェースである。

### 高階関数1

関数を引数とする関数も定義できる。
```fsharp
//定義
let f(x:int0,g:int0->double0) = g x
//使い方
let h (x:int0) = x - 1.2
a <== f(b,h)
```
「`int0->double0`」は、`int0`を受け取り`double0`を返す関数を意味する。

### 高階関数2

```fsharp
//定義
let f(x:int0,y:int0,g:(int0*int0)->int0) = g (x,y)
//使い方
let h (x:int0,y:int0) = x - y
a <== f(b,c,h)
```
「`(int0*int0)->int0`」は、「タプル`(int0*int0)`」を受け取り`int0`を返す関数を意味する。

### 高階関数3 

```fsharp
//定義
let f (x:int0) (y:int0) (g:int0->int0->int0) = g x y
//使い方
let h (x:int0) (y:int0) = x - y
a <== f b c h
```
「`int0->int0->int0`」は、`int0`を2個受け取り`int0`を返す関数を意味する
上の例では、`h`に引数`x`と`y`が与えられた後の値が`x-y`で計算される。では`h`自体の定義は何なのか？以下のように書き直すと`h`の定義が明白になる。
```fsharp
//定義
let f (x:int0) (y:int0) (g:int0->int0->int0) = g x y
//使い方
let h = fun (x:int0) (y:int0) -> x - y //hは関数（xとyを受け取り、その差を返す）
a <== f b c h
```
関数`h`をこの次の行でしか使わないのであれば、わざわざ関数に`h`のような名前を付けて扱う必要はない。
```fsharp
//定義
let f (x:int0) (y:int0) (g:int0->int0->int0) = g x y
//使い方
a <== f b c (fun (x:int0) (y:int0) -> x - y)
```
「`fun (x:int0) (y:int0) -> x - y`」は**無名関数（ラムダ式）**という。全体を括弧で括っているが、あまり括弧を多用すると読みにくくなる。以下のように書いても良い

```fsharp
//定義
let f (x:int0) (y:int0) (g:int0->int0->int0) = g x y
//使い方
a <== f b c <| fun (x:int0) (y:int0) -> x - y
```
反復処理`ctx.iter.range`や条件分岐`ctx.br.if1`等もこれと同様に高階関数として定義されている。

### 関数を返す関数 

与えられた変数`x`に対し、`n`を足す関数を返す関数
```fsharp
//定義
let f (n:int) = (fun (x:int0) -> x + n)
//使い方
let g = f 4 //gは与えられた値に4を足す関数
ctx.print.t (g 1) //表示される値は5
```
`f`の定義は以下のように書いても同じである
```fsharp
//定義
let f (n:int) (x:int0) = x + n
//使い方
let g = f 4 //gは与えられた値に4を足す関数
ctx.print.t (g 1) //表示される値は5
```
関数`f`は二つの引数`x`と`n`を受け取る関数になっているが、4行目では`f`に一つの引数しか与えていない。
この「`f 4`」は、「あともう一つの引数(`x`)が与えられれば計算結果が確定する」すなわち「`x`を受け取って値を返す関数」として機能する。このような機能をカリー化という。

以下のようなコードがあるとする。
```fsharp
ctx.iter.num 10 <| fun i ->
    ctx.print.t i
```
カリー化を使うと以下のように書ける（「`ctx.iter.num 10`」の部分が「`loop10`」に置き換わったと考える）
```fsharp
let loop10 = ctx.iter.num 10
loop10 <| fun i ->
    ctx.print.t i
```
反復回数が決まった反復処理の定義ができる。

## ファイル入出力
[トップへ戻る](#aqualis)

コード上で出力した値を別のファイルに保存したり、また逆にファイルに保存されたデータを使いたい場合がある。以下にその方法を記す。

### ファイルへの書き込み 

変数`x`、`y`、`z`の値をファイル「`test.dat`」に書き込む
```fsharp
ctx.ch.id <| fun (x,y) ->
    x <== 1
    y <== 2.0
    ctx.io.fileOutput "test.dat" <| fun wr ->
        wr.t "aaa" //文字列を書き込み
        wr.t x //変数を書き込み
        wr.tt <| x++y //2個以上の変数をタブ区切りで書き込み
```
以下はエラーになる
```fsharp
let x = 1
let y = 2.0
ctx.io.fileOutput "test.dat" <| fun wr ->
    wr.tt <| x++y
```
複数のファイルを同時に開くことも可能。その際は書き込み指定子「`wr`」の名前を変える
```fsharp
ctx.ch.id <| fun (x,y) ->
    x <== 1
    y <== 2.0
    ctx.io.fileOutput "test1.dat" <| fun wr1 ->
        ctx.io.fileOutput "test2.dat" <| fun wr2 ->
            wr1.t x //test1.datに書き込み
            wr2.t x //test2.datに書き込み
```
ファイル名は整数の変数を指定することも可能
```fsharp
ctx.ch.i <| fun n ->
    n <== 4
    ctx.io.fileOutput ("test"++n++".dat") <| fun wr -> //ファイル名は「test00004.dat」
```

### ファイルからの読み込み 

以下のような内容のテキストファイル"test.dat"があるとき、
```
           3    -1.230000000000000E+001
```
ファイルの読み込みは以下のようにする。
```fsharp
ctx.ch.id <| fun (x,y) ->
    ctx.io.fileInput "test.dat" <| fun rd ->
        rd <| x++y
```

### バイナリファイルと配列の保存

`ctx.io.binfileOutput`と`ctx.io.binfileInput`でバイナリファイルを開き、`wr.b`で値を書き込み、`rd.b`で読み込める。読み込む値の型と順序は書き込み側に合わせる。配列やスカラーをまとめて保存する`ctx.io.save_text`（テキスト形式）、`ctx.io.save`（バイナリ形式）と、対応する`ctx.io.load`も用意されている。

```fsharp
ctx.ch.d <| fun value ->
    value <== 1.5
    ctx.io.binfileOutput "value.bin" <| fun wr ->
        wr.b value
```

## 線形代数演算
[トップへ戻る](#aqualis)

### 単独の連立方程式

連立方程式

$$
\begin{align}
A\boldsymbol{x} = \boldsymbol{b}
\end{align}
$$

を解く。 $A$ は2次元配列、 $\boldsymbol{b}$ は1次元配列。例えば、

$$
\begin{align}
A &=
\begin{bmatrix}
1 & 2 \\
3 & 4 
\end{bmatrix}
,
\\
\boldsymbol{b} &=
\begin{bmatrix}
5 \\
6 
\end{bmatrix}
\end{align}
$$

のとき、`A`と`b`を

```fsharp
A[0,0] <== 1.0
A[0,1] <== 2.0
A[1,0] <== 3.0
A[1,1] <== 4.0
b[0] <== 5.0
b[1] <== 6.0
```

とする。

```fsharp
ctx.la.solve_simuleq(A,b)
```

とすると、`b`に連立方程式の解 $A^{-1}\boldsymbol{b}$ が代入された状態になる。

サンプル：上記の連立方程式の求解（ $x_1=-4$ 、 $x_2=4.5$ ）

```fsharp
//#############################################################################
// Test: simultaneous equation
let projectname = "test_simuleq"
let version = "1.0.0"
//#############################################################################
 
let outputdir = @"C:\home\work"

#r "nuget: Aqualis, 188.1.7"
 
open Aqualis
 
Compile [Fortran] outputdir projectname version <| fun ctx ->
    ctx.ch.d2 (2,2) <| fun A ->
        ctx.ch.d1 2 <| fun b ->
            A[0,0] <== 1.0
            A[0,1] <== 2.0
            A[1,0] <== 3.0
            A[1,1] <== 4.0
            b[0] <== 5.0
            b[1] <== 6.0
            ctx.la.solve_simuleq(A,b)
            b.foreach <| fun i -> ctx.print.tt <| i++b[i]
```

### 複数の連立方程式の解

係数行列が同じ複数の連立方程式

$$
\begin{align}
A\boldsymbol{x}_1 &= \boldsymbol{b}_1 \\
A\boldsymbol{x}_2 &= \boldsymbol{b}_2 \\
&\vdots \\
A\boldsymbol{x}_N &= \boldsymbol{b}_N
\end{align}
$$

を解く。 $\boldsymbol{b}_1, \boldsymbol{b}_2, \cdots, \boldsymbol{b}_N$ を並べた2次元配列`b`を用意し

```fsharp
ctx.la.solve_simuleqs(A,b)
```

とすると、`b`に連立方程式の解 $A^{-1}\boldsymbol{b}_1, A^{-1}\boldsymbol{b}_2, \cdots, A^{-1}\boldsymbol{b}_N$ が代入された状態になる。

## OpenMP
[トップへ戻る](#aqualis)

### 基本

以下は`ctx.iter.num`を並列化する例

```fsharp
ctx.omp.parallelize <| fun pctx ->
    pctx.iter.num 12 <| fun i ->
        //ここが並列化される
```
CPUのスレッドごとに変数iの値がそれぞれ割り当てられ、
同時にそれぞれの処理が行われる。
同時に処理する数を指定したい場合は次のようにする。

```fsharp
ctx.omp.parallelize_th 6 <| fun pctx ->    //<--6並列
    pctx.iter.num 12 <| fun i ->
        //ここが並列化される
```
thの横の数字が指定したいスレッド数でこの場合同時に
6並列処理することができる。
何も指定しない場合は、コンパイラと実行環境がスレッド数を決める。

### プライベート変数

並列化した反復処理のループカウンタは、スレッドごとのプライベート変数として自動的に生成される。共有変数を作業用変数として更新するとデータ競合が起きるため、可能な限りループカウンタをそのまま使用する。

```fsharp
ctx.ch.i <| fun sum ->
    sum <== 0
    ctx.ch.i1 10000 <| fun a ->
        ctx.omp.parallelize <| fun pctx ->
            pctx.iter.num 10000 <| fun i ->
                a[i] <== i+1
        ctx.iter.num 10000 <| fun i ->
            sum <== sum + a[i]
        ctx.print.t sum
```
この例では、配列への書き込みだけを並列化し、共有変数`sum`の加算は並列領域の外で行う。加算自体を並列化する場合は、`ctx.omp.reduction`または`ctx.omp.reduction_th`を使用する。

## OpenACC

### 基本

基本的な書き方はOpenMPと同じ。ただしスレッド数は指定できず、生成対象言語はFortranまたはC99に限られる。
```fsharp
ctx.oacc.parallelize <| fun pctx ->
    pctx.iter.num 12 <| fun i ->
        //ここが並列化される
```

OpenACCは並列化部分をGPUなどのアクセラレータで実行する。現バージョンの公開APIには、旧版の`ctx.ch.copyin_*`、`ctx.ch.copyout_*`ヘルパーはないため使用しない。

## クラス定義例
[トップへ戻る](#aqualis)

以下のコードでクラス`testClass1`を定義できる。Fortran、C言語ではフィールドを構造体、メソッドをインライン展開して実装される。

```fsharp
/// <summary>
/// testClass1
/// </summary>
type testClass1(sname_,name,ctx:Aqualis) =
    inherit structureValue(sname_,name,ctx)
    /// クラス名
    static member sname = "testClass1"
    /// 既存の生成済み変数をtestClass1としてラップするための型情報
    static member Descriptor : StructureDescriptor<testClass1> =
        { StructureName = testClass1.sname
          Wrap = fun (n,targetContext) -> testClass1(testClass1.sname,n,targetContext) }
    /// コンストラクタ
    new(name,ctx:Aqualis) =
        ctx.str.reg(testClass1.sname,name)
        testClass1(testClass1.sname,name,ctx)
    /// フィールド1
    member public __.n1 = ctx.str.i0(sname_,name,"x1")
    /// フィールド2
    member public __.x1 = ctx.str.d0(sname_,name,"y1")
    /// フィールド3
    member public __.z1 = ctx.str.z0(sname_,name,"x2")
```

構造体配列ごとの派生クラスは不要であり、同じ`Descriptor`から1～3次元配列を生成できる。

### 使用例

```fsharp
Compile [Fortran] outputdir projectname version <| fun ctx ->
    
    //testClass1型変数（変数名：u）を生成
    let u = testClass1("u",ctx)
    //フィールドへのアクセスは「変数名.フィールド名」
    u.n1 <== 1
    u.x1 <== 2.0
    u.z1 <== 3.0+asm.uj*4.0
    ctx.print.tt <| u.n1 ++ u.x1 ++ u.z1
    
    //testClass1型1次元配列（配列名：v）を生成
    let v = structureArray1<testClass1>(testClass1.Descriptor,"v",0,ctx)
    //配列要素数を指定してメモリ確保
    v.allocate(10)
    //配列へのアクセス
    v.foreach <| fun i ->
        v[i].n1 <== 1
        v[i].x1 <== 2.0
        v[i].z1 <== 3.0+asm.uj*4.0
        ctx.print.tt <| v[i].n1 ++ v[i].x1 ++ v[i].z1

    //固定長2次元・3次元配列
    let matrix = structureArray2<testClass1>(testClass1.Descriptor,"matrix",3,4,ctx)
    let tensor = structureArray3<testClass1>(testClass1.Descriptor,"tensor",2,3,4,ctx)
    matrix[1,2].x1 <== 1.0
    tensor[0,1,2].z1 <== 2.0
```

## シンボリック微分
[トップへ戻る](#aqualis)

関数 $f(x)$ とその微分 $g(x)=\mathrm{d}f(x)/\mathrm{d}x$ を代数的に計算する

$$
\begin{align}
f(x) &= 2x^2+3x
\\
g(x) &= \frac{\mathrm{d}f(x)}{\mathrm{d}x}
\end{align}
$$

```fsharp
ctx.ch.d <| fun x ->
    //関数f
    let f(x:double0) = 2*x*x+3*x
    //関数fのx微分
    let g(x:double0) = asm.diff(f x,x)
    
    //微分値の確認
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (4*x+3)
```

関数を含む式も微分できる。

$$
\begin{align}
f(x) &= 2x\sin(3x)
\\
g(x) &= \frac{\mathrm{d}f(x)}{\mathrm{d}x}
\end{align}
$$

```fsharp
ctx.ch.d <| fun x ->
    //関数f
    let f(x:double0) = 2*x*asm.sin(3*x)
    //関数fのx微分
    let g(x:double0) = asm.diff(f x,x)
    
    //微分値の確認
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (2*asm.sin(3*x)+6*x*asm.cos(3*x))
```

$$
\begin{align}
f(x) &= \frac{2\sin(3x)}{\sqrt{x^2+1}}
\\
g(x) &= \frac{\mathrm{d}f(x)}{\mathrm{d}x}
\end{align}
$$

```fsharp
ctx.ch.d <| fun x ->
    //関数f
    let f(x:double0) = 2*asm.sin(3*x)/asm.sqrt(x*x+1)
    //関数fのx微分
    let g(x:double0) = asm.diff(f x,x)
    
    //微分値の確認
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (6*asm.cos(3*x)/asm.sqrt(x*x+1) - 2*x*asm.sin(3*x)/asm.pow(x*x+1,1.5))
```

### 級数の微分

$$
\begin{align}
f(x) &= 2\sum_{i=1}^5 (ix^2+1)
\\
g(x) &= \frac{\mathrm{d}f(x)}{\mathrm{d}x}
\end{align}
$$

```fsharp
ctx.ch.d <| fun x ->
    //関数f
    let f(x:double0) = 2*(asm.dSum (1,5) <| fun i -> i*x*x+1)
    //関数fのx微分
    let g(x:double0) = asm.diff(f x,x)
    
    //微分値の確認
    ctx.iter.num 100 <| fun i ->
        x <== 0.1*i
        ctx.print.tt <| x ++ (g x) ++ (2*(asm.dSum (1,5) <| fun i -> 2*i*x))
```

級数を含む式の微分では、同じ級数の計算を何度も行うことがある（以下の例では2回）

$$
\begin{align}
f(x)
&= \frac{\displaystyle \left[2x+\sum_{i=1}^5 (ix^2+1)\right]^2}{x+1}
\\
g(x)
&= \frac{\mathrm{d}f(x)}{\mathrm{d}x}
\\
&= \frac{\displaystyle 2 \left[ 2x+\sum_{i=1}^5 (ix^2+1) \right] \left[ 2+\sum_{i=1}^5 (2ix) \right] }{x+1}
-\frac{\displaystyle \left[2x+\sum_{i=1}^5 (ix^2+1)\right]^2}{(x+1)^2}
\end{align}
$$

```fsharp
  ctx.ch.d <| fun x ->
      //関数f
      let f(x:double0) = asm.pow(2*x+(asm.dSum (1,5) <| fun i -> i*x*x+1),2)/(x+1)
      //関数fのx微分
      let g(x:double0) = asm.diff(f x,x)
      
      //微分値の確認
      ctx.iter.num 100 <| fun i ->
          x <== 0.1*i
          ctx.print.tt <| x ++ (g x) ++ (2*(2*x+(asm.dSum (1,5) <| fun i -> i*x*x+1))*(2+(asm.dSum (1,5) <| fun i -> 2*i*x))/(x+1)-asm.pow(2*x+(asm.dSum (1,5) <| fun i -> i*x*x+1),2)/asm.pow(x+1,2))
```

`asm.iLet`、`asm.dLet`、`asm.zLet`を使うと、一度計算した式の値を一時変数として再利用できる。整数式には`iLet`、実数式には`dLet`、複素数式には`zLet`を使用する。

```fsharp
  ctx.ch.d <| fun x ->
      //関数f
      let f(x:double0) =
          asm.dLet (asm.dSum (1,5) <| fun i -> i*x*x+1) <| fun tmp ->
              asm.pow(2*x+tmp,2)/(x+1)
      //関数fのx微分
      let g(x:double0) = asm.diff(f x,x)
      //微分値の確認
      ctx.iter.num 100 <| fun i ->
          x <== 0.1*i
          //数式内の級数を評価し、一時変数に保存
          (f x).eval()
          ctx.print.tt <| x ++ (g x)
```

### 配列要素による微分

```fsharp
    let N = 100
    ctx.ch.d1 N <| fun x ->
    ctx.ch.d1 N <| fun y ->
        //関数f
        let f(x:double1) = 2*(asm.dSum (1,N) <| fun i -> i*asm.pow(x[i],2)+1)
        //関数fのx[j]微分
        let g(x:double1,j:int0) = asm.diff(f x,x[j])
        //xの初期化
        ctx.iter.num N <| fun i ->
            x[i] <== 0.1*i
        //微分計算 y[i] = df/d(x[i])
        ctx.iter.num N <| fun j ->
            y[j] <== g (x,j)
        //微分値の確認
        ctx.iter.num N <| fun j ->
            ctx.print.tt <| j ++ y[j] ++ (2*j*2*x[j])
```

## 生成結果と診断情報

[トップへ戻る](#aqualis)

### 診断情報の取得

`CompileWithDiagnostics`は`Compile`と同じ引数でコードを生成し、`OutputFiles`（生成ファイルのパス）と`Diagnostics`（警告など）を返す。診断情報をプログラムから処理するときに使用する。`Compile`は収集した診断情報を標準エラー出力に表示する。

```fsharp
let result =
    CompileWithDiagnostics [C99] outputdir projectname version <| fun ctx ->
        ctx.print.s "Hello"

for diagnostic in result.Diagnostics do
    printfn "%s: %s" diagnostic.Code diagnostic.Message
```

`CompileWithDiagnosticPolicy`では`DiagnosticPolicy.defaults`を変更し、警告をエラーとして扱うか、収集する診断情報の最大件数を指定できる。エラー診断がある場合、または警告をエラーとして扱う設定で警告がある場合は、`AqualisCompilationException`が発生し、生成結果は公開されない。

### 生成ファイルの管理

正常終了した`Compile`系の呼び出しは、出力先にプロジェクトごとの`.aqualis-generated-<project>.json`を作成する。次回同じプロジェクトを生成すると、前回の管理対象から今回生成されなかったファイルを削除する。管理対象外のファイルは残る。前回生成後に管理対象ファイルを手で変更した場合は、その変更を上書き・削除せずに生成を停止する。初回のマニフェスト作成以前に存在したファイルは自動で管理対象にならない。同じ出力先への複数プロセスからの同時生成は避ける。

## 高度な数値計算

[トップへ戻る](#aqualis)

### FFTと補間

`ctx.fft1`と`ctx.fft2`には、複素数配列の1次元・2次元FFTと逆FFTがある。`fft`/`ifft`にはプラン名、入力配列、出力配列を渡す。同じ配列を入出力の両方に渡すこともできる。FortranとC99の生成コードはFFTW3を使用するため、コンパイル・実行環境にFFTW3が必要である。Pythonの生成コードはNumPyのFFTを使用する。

```fsharp
ctx.ch.z1 128 <| fun signal ->
    ctx.fft1.fft("forward_plan", signal, signal)
    ctx.fft1.ifft("inverse_plan", signal, signal)
```

`ctx.interpolate.linearDouble(id, dataX, dataY)`と`linearComplex`は、標本点間の線形補間を行う。`dataX`は昇順で重複のない有限値を2点以上指定し、`dataY`は同じ長さにする。`splineDouble()`と`splineComplex(isComplex)`では3次スプライン補間を作成できる。補間範囲外の値はエラーとなる。

### 線形代数と最適化

`ctx.la`には、前述の連立方程式に加え、逆行列、行列式、階数、特異値分解、固有値、最小二乗などのLAPACKを利用する演算がある。実数・複素数版や引数の形は演算ごとに異なる。生成コードの実行には対応するLAPACK/BLASライブラリが必要となる。`ctx.optimization`には勾配降下法、共役勾配法、ニュートン法、準ニュートン法による最小化がある。目的関数に加え、手法に応じて勾配やヘッセ行列を渡す。

### OpenMPの集約

共有変数を並列ループ内で加算するには`ctx.omp.reduction`を使う。演算子は`"+"`、`"-"`、`"*"`に対応し、スレッド数を指定する版は`reduction_th`である。OpenMPのコード生成はFortranとC99に対応する。

```fsharp
ctx.ch.i <| fun total ->
    total <== 0
    ctx.omp.reduction(total, "+") <| fun pctx ->
        pctx.iter.num 100 <| fun i ->
            total <== total + i
```

## データの可視化

[トップへ戻る](#aqualis)

`graph1d.makeGraph`は数値データからSVGの1次元グラフを作成する。`plot2d.Plot`は格子状の実数・複素数データを読み、色分けした24ビットBMP画像を出力する。`plot2d`には自動・手動の色範囲、グラデーション、複素数の位相や絶対値などの表示方法がある。これらは生成した数値データを可視化するためのF#側のAPIである。

## Webコンテンツの生成

[トップへ戻る](#aqualis)

### HTML・JavaScript・PHP

`HTML`、`HTMLSequenceDiagram`、`JavaScript`、`PHP`を生成先として選択できる。`ctx.html`はHTML要素、フォーム、表、数式表示、図やアニメーションを組み立てる。`ctx.php`はPHPの変数、条件分岐、JSONの読み書きなどを扱い、フォーム入力は`ctx.form`からも利用できる。Web向けのAPIは生成先に応じて使い分ける。

### SVG図形のグループ化

`figure.group (dx,dy) code`は`<g transform="translate(dx,dy)">`の中に図形を出力する。座標は右向きがx正、下向きがy正で、移動量はSVG内の座標単位。グループは入れ子にでき、閉じた後の図形には移動が適用されない。折れ線の既存メソッド名は`polyLine`。

```fsharp
ctx.html.fig position.Origin <| fun (f,_) ->
    let pen = Style[stroke.color "#000000";stroke.width 4.430874]
    f.group (0.017927,0.) <| fun () ->
        f.line pen (position(753.248553,459.256588)) (position(753.248553,20.600078))
        f.polygon (Style[stroke.color "#000000";fill.color "#000000";stroke.width 1.476958])
            [position(760.893850,44.701841);position(753.248553,16.169204);position(745.603256,44.701841)]
        f.polyLine (Style[stroke.color "#0000ff";stroke.width 4.430874;fill.color "none"])
            [for i in 0..100 ->
                let x = float i * 10.
                position(x,200.+100.*sin(x/100.))]
```

既存の`html.fig`は、図形全体の範囲を計測してからSVGを出力するため、コールバックを2回実行する。`group`の移動量も計測に含まれる。コールバック内では描画用の計算を行い、ファイル書き込みやカウンターの更新などの副作用を避ける。SVGの位置・表示サイズ・viewBoxを指定どおりに保つ場合は、次の`figFixed`を使う。

`figure`を直接構築する場合、グループの出力には囲み要素用のwriterも渡す（`figure(html.taga, fun (tag,attributes) code -> html.tagb (tag,attributes) code)`）。従来の単一writerのコンストラクターは、グループを含まない図形と範囲計測に引き続き利用できる。

### 固定座標の図と画素タイル

`html.figFixed(position,width,height)`は、図の位置と表示サイズをCSSのpx値で指定する。位置は包含する配置済みHTML要素からの相対座標。コールバックを1回だけ実行し、図形の範囲計測・余白追加・座標補正を行わない。既定のviewBoxは`0 0 width height`で、図内の1座標単位が1pxに対応する。

```fsharp
ctx.html.figFixed(position(40.,80.),900.,650.) <| fun f ->
    let values = [[0;1;0];[1;0;1]]
    f.pixelGrid(position(20.,30.),24.,values,PixelColor.binary("#000000","#ffffff"),
                style=Style[stroke.color "#777777";stroke.width 1.])
    f.pixelGrid(position(140.,30.),20.,[[0;128;255];[64;192;32]])
    f.pixelGrid(position(260.,30.),20.,[[(255,0,0);(0,128,255)]],PixelColor.rgb,gap=2.)
    f.pixelGrid(position(20.,120.),24.,values,PixelColor.binary("none","#ff00ff"),
                style=Style[fill.opacity 0.2])
```

`pixelGrid`の座標は左上、画素サイズは正方形の一辺。リストは上から順に行を並べ、各行の値は左から右へ並べる。各行の長さは同じにする。空の画像は何も描画しない。`gap`は隣り合う画素の間隔で、既定は0。各画素の外側に余分な間隔は付かない。

色変換を省略した場合は整数0～255のグレースケール（0が黒、255が白）。`PixelColor.gray`は実数0～1、`PixelColor.rgb`は8bit RGB、`PixelColor.binary`は0と1に対応する色を明示する。任意の画素値も`value -> CSS色文字列`の関数で表せる。値の自動正規化は行わない。`style`で枠線や透明度を指定でき、塗り色は画素ごとの変換結果で決まる。SVGのrectを出力するため、ラスター画像ファイルは生成しない。

異なる内部座標系を使う図では、`figFixed(...,viewBox=(vx,vy,vw,vh),aspectRatio=SvgAspectRatio.Meet)`のように明示する。`Stretch`（既定）は縦横を表示枠に合わせ、`Meet`は縦横比を保って中央に収め、`Slice`は枠を覆う大きさにする。viewBoxを変更した場合は、その変換に従って図形や線幅が表示される。

### 図形の小数寸法・ID・数値パス

従来の`f.rect style position width height`などの呼び出しを維持しつつ、小数寸法やIDを指定するタプル形式も利用できる。

```fsharp
ctx.html.figFixed(position(40.,80.),900.,650.) <| fun f ->
    let pen = Style[stroke.color "#2463ad";stroke.width 1.5;fill.color "none"]
    f.rect(pen,position(10.25,20.5),45.5,30.25,id="frame")
    f.ellipse(pen,position(120.,70.),20.5,35.25,id="oval")
    f.circle(pen,position(180.,70.),12.5)
    f.arc(pen,position(180.,140.),30.,0.,3.*System.Math.PI/2.,id="circular-arc")
    f.line(pen,position(10.,10.),position(40.,20.),id="ray")
    f.polygon(pen,[position(200.,10.);position(220.,30.);position(180.,30.)],id="triangle")
    f.polyline(pen,[position(10.,100.);position(30.,120.);position(60.,105.)],id="wave")
    f.grid(pen,position(250.,20.),3,2,20.5,20.5)
    f.curve(pen,0.,2.*System.Math.PI,100,(fun t -> position(20.+40.*t,220.-30.*sin t)))
    f.path(pen,[SvgPathCommand.MoveTo(position(350.,20.));
                SvgPathCommand.ArcTo(20.,30.,0.,false,true,position(390.,20.))],id="arc")
    f.path(Style[{Key="visibility";Value="hidden"}],[],id="animated-arc")
```

`arc(style,center,radius,startAngle,endAngle,?id)`は、中心座標・半径・開始角・終了角から、常に反時計回りの円弧をSVGの`A`コマンドで描く。角度はラジアンで、右方向が0、上方向がπ/2。図形の座標は右向き・下向きが正のままで、円周上の点は`(center.x+radius*cos θ,center.y-radius*sin θ)`となる。終了角が開始角より小さい場合も、0をまたいで反時計回りに進む。角度差は2πを法として扱い、同じ角度なら円弧を描かず、0でない2πの整数倍なら二つの`A`コマンドで円を一周描く。パスは閉じず、塗りと線は指定したスタイルに従う。半径は有限の非負値、角度とその差は有限値を指定する。`f.arc style center radius (startAngle,endAngle)`形式も使える。`html.fig`では円弧の範囲を自動計測するため、`bounds`の指定は不要。`group`と`figFixed`にも対応する。

`grid`はセル境界を共有し、一つの境界線を一回だけ描く。`curve`は始点・終点を含めて指定区間を等分し、座標を返す関数から折れ線を作る。自動的な軸の反転や拡大縮小は行わない。小数の破線間隔には`stroke.dasharrayFloat [3.5;2.25]`を使う。

`SvgPathCommand`は絶対座標の`MoveTo`、`LineTo`、`CubicTo`、`QuadraticTo`、`ArcTo`、`Close`を持つ。空リストはアニメーション用の空のpath要素になる。範囲計測型の`html.fig`で空でないパスを描く場合は、`bounds={Left=...;Top=...;Right=...;Bottom=...}`でパス全体を含む局所座標の矩形を渡す。`figFixed`では不要。

### レコードとラムダ式による連結パス

`f.path (strokeColor,fillColor) code`の中では、円弧や直線をレコードで指定して、一つのSVGパスへ順に追加できる。`open Aqualis.FigurePath`を指定すると、次の形式で呼び出せる。`FigurePath.Arc`と`FigurePath.Line`は、既存のアニメーション用の`Aqualis.Arc`・`Aqualis.Line`とは別の型。

```fsharp
open Aqualis.FigurePath

ctx.html.figFixed(position.Origin,60.,40.,viewBox=(-20.,-20.,60.,40.)) <| fun f ->
    f.path ("#231815","none") <| fun () ->
        f.arc {Center=position(0.,0.);Radius=D 10.;StartAngle=D 0.;EndAngle=asm.pi} <| fun (p1,p2) ->
            f.line {StartPoint=p2;EndPoint=p2+position(1.,0.)} <| fun (q1,q2) ->
                f.close()
```

この例は`M 10 0 A 10 10 0 0 0 -10 0 L -9 0 Z`を一つの`path`要素として出力する。各コールバックの引数は、そのメソッド自身が追加した図形の始点と終点で、型は`position * position`。後続の図形の始点は、現在の終点と座標値が一致している必要がある。始点を`p2`から求めると、そのまま接続できる。円弧は常に反時計回りで、角度はラジアン。中心座標には`position`を使い、半径・角度の`double0`式は有限の定数に簡約できる必要がある。実行時変数を含む式には対応しない。

`f.close()`は、現在の終点とパスの最初の始点をSVGの`Z`コマンドでつないで閉じる。閉じた後の現在点はその始点になるため、さらに区間を追加する場合は、その点から開始する。空のパスでの呼び出しや、区間を追加せずに繰り返す`close()`は何もしない。`f.path`スコープの外では呼び出せない。

`html.fig`では全区間の範囲を自動計測する。`group`はパス全体にも個々の区間にも適用でき、コールバックには各グループの局所座標の端点が渡る。パス内のグループ移動はコマンドの座標に反映され、一つのパスを維持する。空のパスは何も出力しない。コールバックが例外で終了した場合は、そのパスのコマンドと範囲を破棄する。同じ`figure`で`path`スコープを入れ子にはできず、レコード形式の`arc`・`line`はこのスコープ内で使う。パスは自動で閉じない。既存のスタイル指定付き`arc`・`line`や、コマンドリストを渡す`path`も引き続き利用できる。

### 3D座標を投影した図形

`figure.line3D`、`polygon3D`、`circle3D`は、`gensvg.fs`と同じ`Setting3D`を使い、3D座標を2Dの図内座標に投影する。座標は`(x,y,z)`の実数タプル、描画スタイルは他の`figure`メソッドと同じ`Style`で指定する。

```fsharp
let projection =
    { DirX=30.; DirY=150.; DirZ=90.
      ScaleX=1.; ScaleY=1.; ScaleZ=1. }

ctx.html.figFixed(position.Origin,400.,300.) <| fun f ->
    let pen = Style[stroke.color "#2463ad";stroke.width 1.5;fill.color "none"]
    f.group (200.,180.) <| fun () ->
        f.line3D(pen,(0.,0.,0.),(80.,0.,0.),projection,id="x-axis")
        f.polygon3D(pen,[(0.,0.,0.);(80.,0.,0.);(80.,50.,0.);(0.,50.,0.)],projection)
        f.circle3D(pen,(40.,25.,30.),8.,projection)
        f.circle3D(pen,(40.,25.,60.),12.,(0.,270.),projection,id="arc-3d")
        f.circle3Dxy(pen,(40.,25.,0.),20.,64,projection,id="circle-xy")
        f.circle3Dyz(pen,(40.,25.,0.),20.,64,projection,id="circle-yz")
        f.circle3Dzx(pen,(40.,25.,0.),20.,64,projection,id="circle-zx")
```

`DirX`・`DirY`・`DirZ`は、投影後の各軸の方向を度数法で指定する。`ScaleX`・`ScaleY`・`ScaleZ`は各軸の倍率で、負値や0も指定できる。投影座標は`X = Σ Scale_i * coordinate_i * cos(Dir_i)`、`Y = -Σ Scale_i * coordinate_i * sin(Dir_i)`。3D原点は図内の`(0,0)`に対応する。図を配置するには上の例のように`group`を使う。`html.fig`では投影後の図形の範囲を自動計測する。

`polygon3D`は閉じた多角形を描く。頂点タプルのリストのほか、`f.polygon3D(style,(xs,ys,zs),projection)`の形式で長さの等しい3本の座標リストも渡せる。`circle3D`は参考元と同様、中心座標を投影し、半径は図内座標の長さとしてそのまま使う。角度ペアを渡す円弧版も度数法で、常に反時計回りに描く。2Dの`figure.arc`の角度はラジアンなので区別する。座標・投影設定・投影結果には有限値を指定する。

`circle3Dxy`・`circle3Dyz`・`circle3Dzx`は、それぞれXY・YZ・ZX平面上の円周の各点を投影する。`f.circle3Dxy(style,center,radius,segments,projection,?id)`の形式で指定し、他の2平面も同じ引数を使う。`segments`は3以上の分割数で、大きくするほど円に近い形になる。半径は有限の非負値。`gensvg`と同じく角度`2π/segments`から円周を等分し、XYは`(cx+r*cos θ,cy+r*sin θ,cz)`、YZは`(cx,cy+r*cos θ,cz+r*sin θ)`、ZXは`(cx+r*cos θ,cy,cz+r*sin θ)`の点を投影する。出力は`segments`頂点の閉じたSVG多角形で、投影設定に応じて楕円状や直線状になる。投影後の頂点から範囲を計測し、グループ移動にも対応する。

カリー化形式の`f.line3D style projection startPoint endPoint`、`f.polygon3D style projection vertices`、`f.circle3D style projection center radius`、`f.circle3Dxy style projection center radius segments`（`yz`・`zx`も同様）も利用できる。タプル形式では任意の`id`を指定できる。

### 外部アセットと安全な入力処理

生成HTMLは標準では外部CDNを参照しない。MathJaxまたはフォントを使う場合は、配置済みのファイルへの相対URLか、明示的に選んだHTTPS URLを指定する。Aqualisはこれらの外部アセットを同梱・ダウンロードしない。

```fsharp
Compile [HTML] outputdir projectname version <| fun ctx ->
    ctx.HtmlAssets.UseMathJax(Url.relative "assets/mathjax/tex-chtml.js")
    ctx.HtmlAssets.UseFontStylesheet(Url.relative "assets/fonts.css")
    // ここにHTMLの本文を記述
```

PHP向けにはセッション管理、CSRFトークン、型付きのリクエスト/レスポンス、JSONスキーマ検証を行うAPIもある。ファイルアップロードを利用する場合は、[非公開の保存先に関する導入要件](php-upload-storage-jp.md)を確認する。
