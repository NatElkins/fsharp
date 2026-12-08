// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

module HotReload.HotReloadCompileTests

open Xunit

open FSharp.Test.Compiler

let private hotReloadCompile (options: string list) (source: string) =
    FSharp source
    |> asLibrary
    |> withOptions [ "--test:HotReloadDeltas"; "--debug:portable"; "--optimize-"; yield! options ]
    |> compile

[<Theory>]
[<InlineData("--debug-", 2031)>]
[<InlineData("--optimize+", 2032)>]
[<InlineData("--debug:embedded", 2033)>]
let ``The hot reload flag rejects options it cannot work with`` (option: string, errorCode: int) =
    hotReloadCompile [ option ] "module M\nlet f () = 1"
    |> shouldFail
    |> withErrorCode errorCode
    |> ignore
