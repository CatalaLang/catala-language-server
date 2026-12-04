(* This file is part of the Catala project. Copyright (C) 2026 Inria.

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Catala_utils
open Shared_ast

let t x : typ = x, Pos.void
let int = t (TLit TInt)
let date = t (TLit TDate)
let fn = t (TArrow ([int], int))
let name s = s, Pos.void
let struct_ s fields = StructName.fresh [] (name s), fields

let fields l =
  List.fold_left
    (fun m (f, ty) -> StructField.Map.add (StructField.fresh (name f)) ty m)
    StructField.Map.empty l

let with_fn = struct_ "With_fn" (fields ["f", fn])

(* The result types of three scopes: [Month] takes a date, [Apply] a function;
   both give a function. [Plain] gives an integer. *)
let month = ScopeName.fresh [] (name "Month")
let month_out = struct_ "Month" (fields ["includes", fn])
let apply = ScopeName.fresh [] (name "Apply")
let apply_out = struct_ "Apply" (fields ["g", fn])
let plain = ScopeName.fresh [] (name "Plain")
let plain_out = struct_ "Plain" (fields ["y", int])

let colour =
  ( EnumName.fresh [] (name "Colour"),
    List.fold_left
      (fun m (c, ty) ->
        EnumConstructor.Map.add (EnumConstructor.fresh (name c)) ty m)
      EnumConstructor.Map.empty
      ["Red", t (TLit TUnit); "Grey", int] )

let decl_ctx =
  let info (out, _) =
    {
      in_struct_name = StructName.fresh [] (name "in");
      out_struct_name = out;
      out_struct_fields = ScopeVar.Map.empty;
      visibility = Public;
    }
  in
  {
    Program.empty_ctx with
    ctx_structs =
      List.fold_left
        (fun m (n, f) -> StructName.Map.add n f m)
        StructName.Map.empty
        [with_fn; month_out; apply_out; plain_out];
    ctx_enums = EnumName.Map.singleton (fst colour) (snd colour);
    ctx_scopes =
      ScopeName.Map.of_list
        [month, info month_out; apply, info apply_out; plain, info plain_out];
  }

let scope_inputs s =
  if ScopeName.equal s month then Some [date]
  else if ScopeName.equal s apply then Some [fn]
  else None

let ( !! ) (n, _) = t (TStruct n)

(* type, enter in the test editor, enter in "run with", expect *)
let table =
  [
    "integer", int, true, true, true;
    "a function", fn, false, false, false;
    "a struct holding a function", !!with_fn, false, false, false;
    ( "an enum, a constructor without payload",
      t (TEnum (fst colour)),
      true,
      true,
      true );
    "a scope's results, taking a date", !!month_out, true, false, false;
    "a scope's results, taking a function", !!apply_out, false, false, false;
    "a scope's results holding no function", !!plain_out, true, true, true;
    "a list of a scope's results", t (TArray !!month_out), true, false, false;
  ]

let () =
  Tezt.Test.register ~__FILE__
    ~title:"what a user can enter, in each editor, or expect"
    ~tags:["unit"; "testui"] (fun () ->
      let wrong =
        List.filter_map
          (fun (what, ty, enter, run_with, expect) ->
            let enter_in editor =
              Testui_types.why_cannot_enter editor decl_ctx ~scope_inputs ty
              = None
            in
            let got =
              ( enter_in Testui_types.Test_editor,
                enter_in Testui_types.Run_with,
                Testui_types.why_cannot_expect decl_ctx ty = None )
            in
            if got = (enter, run_with, expect) then None
            else
              let e, r, x = got in
              Some
                (Printf.sprintf
                   "%s: test editor %b (expected %b), run with %b (expected \
                    %b), expect %b (expected %b)"
                   what e enter r run_with x expect))
          table
      in
      if wrong <> [] then Tezt.Test.fail "%s" (String.concat "\n" wrong);
      Lwt.return_unit);
  Tezt.Test.run ()
