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

(* The cases of [Editor.representation]: a function among the inputs, the
   outputs, both or neither, or as a context variable. *)
let scope s = ScopeName.fresh [] (name s)
let s_none = scope "S_none"
let s_none_out = struct_ "S_none" (fields ["y", int])
let s_in_fn = scope "S_in_fn"
let s_in_fn_out = struct_ "S_in_fn" (fields ["y", int])
let s_out_fn = scope "S_out_fn"
let s_out_fn_out = struct_ "S_out_fn" (fields ["g", fn])
let s_both = scope "S_both"
let s_both_out = struct_ "S_both" (fields ["g", fn])
let s_ctx_fn = scope "S_ctx_fn"
let s_ctx_fn_out = struct_ "S_ctx_fn" (fields ["y", int])

(* [N_x] takes the results of [S_x] and gives a function; [Self_x] takes its
   own results. *)
let n_out_fn = scope "N_out_fn"
let n_out_fn_out = struct_ "N_out_fn" (fields ["g", fn])
let n_both = scope "N_both"
let n_both_out = struct_ "N_both" (fields ["g", fn])
let self_fn = scope "Self_fn"
let self_fn_out = struct_ "Self_fn" (fields ["g", fn])
let self_int = scope "Self_int"
let self_int_out = struct_ "Self_int" (fields ["y", int])

(* [Holds]'s results hold those of [Takes_holds], which takes [Holds]'s: no
   cycle for a call to [Holds], which does not describe its results. *)
let takes_holds = scope "Takes_holds"
let takes_holds_out = struct_ "Takes_holds" (fields ["y", int])
let holds = scope "Holds"

let holds_out =
  struct_ "Holds" (fields ["g", fn; "t", t (TStruct (fst takes_holds_out))])

(* The function is in a list of structs. *)
let list_fn = scope "List_fn"

let list_fn_out =
  struct_ "List_fn" (fields ["l", t (TArray (t (TStruct (fst with_fn))))])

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
        [
          with_fn;
          month_out;
          apply_out;
          plain_out;
          s_none_out;
          s_in_fn_out;
          s_out_fn_out;
          s_both_out;
          s_ctx_fn_out;
          n_out_fn_out;
          n_both_out;
          self_fn_out;
          self_int_out;
          takes_holds_out;
          holds_out;
          list_fn_out;
        ];
    ctx_enums = EnumName.Map.singleton (fst colour) (snd colour);
    ctx_scopes =
      ScopeName.Map.of_list
        [
          month, info month_out;
          apply, info apply_out;
          plain, info plain_out;
          s_none, info s_none_out;
          s_in_fn, info s_in_fn_out;
          s_out_fn, info s_out_fn_out;
          s_both, info s_both_out;
          s_ctx_fn, info s_ctx_fn_out;
          n_out_fn, info n_out_fn_out;
          n_both, info n_both_out;
          self_fn, info self_fn_out;
          self_int, info self_int_out;
          takes_holds, info takes_holds_out;
          holds, info holds_out;
          list_fn, info list_fn_out;
        ];
  }

let scope_inputs s =
  let input name typ = { Editor.name; typ; is_context = false } in
  List.find_map
    (fun (s', inputs) -> if ScopeName.equal s s' then Some inputs else None)
    [
      month, [input "ref_date" date];
      apply, [input "f" fn];
      s_none, [input "x" int];
      s_in_fn, [input "f" fn];
      s_out_fn, [input "x" int];
      s_both, [input "f" fn];
      s_ctx_fn, [input "x" int; { (input "rate" fn) with is_context = true }];
      n_out_fn, [input "s" (t (TStruct (fst s_out_fn_out)))];
      n_both, [input "s" (t (TStruct (fst s_both_out)))];
      self_fn, [input "s" (t (TStruct (fst self_fn_out)))];
      self_int, [input "s" (t (TStruct (fst self_int_out)))];
      takes_holds, [input "s" (t (TStruct (fst holds_out)))];
      holds, [input "x" int];
      list_fn, [input "x" int];
    ]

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
    ~tags:["unit"; "fillable"] (fun () ->
      let wrong =
        List.filter_map
          (fun (what, ty, enter, run_with, expect) ->
            let enter_in editor =
              Result.is_ok
                (Editor.can_represent editor decl_ctx ~scope_inputs ty)
            in
            let got =
              ( enter_in Editor.Test_editor,
                enter_in Editor.Run_with,
                Result.is_ok (Editor.can_assert decl_ctx ty) )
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
  Tezt.Test.register ~__FILE__
    ~title:"a scope's results: a call, a literal or refused"
    ~tags:["unit"; "fillable"] (fun () ->
      let form editor (struct_name, _) =
        match
          Editor.representation (Input editor) decl_ctx ~scope_inputs
            struct_name
        with
        | Ok (Call _) -> "call"
        | Ok Literal -> "literal"
        | Error _ -> "refused"
      in
      let asserted (struct_name, _) =
        match Editor.can_assert decl_ctx (TStruct struct_name, Pos.void) with
        | Ok () -> "literal"
        | Error _ -> "refused"
      in
      (* results, test editor input, "run with" input, expected output *)
      let table =
        [
          s_none_out, ("call", "literal", "literal");
          s_in_fn_out, ("literal", "literal", "literal");
          s_out_fn_out, ("call", "refused", "refused");
          s_both_out, ("refused", "refused", "refused");
          s_ctx_fn_out, ("call", "literal", "literal");
          n_out_fn_out, ("call", "refused", "refused");
          n_both_out, ("refused", "refused", "refused");
          (* a call would hold another, without end *)
          self_fn_out, ("refused", "refused", "refused");
          self_int_out, ("literal", "literal", "literal");
          holds_out, ("call", "refused", "refused");
          list_fn_out, ("call", "refused", "refused");
          (* no scope's results: a literal, whose fields decide; an expected
             value is checked whole *)
          with_fn, ("literal", "literal", "refused");
        ]
      in
      let wrong =
        List.filter_map
          (fun (s, expected) ->
            let got = form Test_editor s, form Run_with s, asserted s in
            if got = expected then None
            else
              let e, r, o = got in
              Some
                (Printf.sprintf "%s: test editor %s, run with %s, output %s"
                   (StructName.to_string (fst s))
                   e r o))
          table
      in
      if wrong <> [] then Tezt.Test.fail "%s" (String.concat "\n" wrong);
      Lwt.return_unit);
  Tezt.Test.register ~__FILE__
    ~title:"a call leaves out a context variable it cannot give"
    ~tags:["unit"; "fillable"] (fun () ->
      match
        Editor.call_arguments decl_ctx ~scope_inputs
          (Option.get (scope_inputs s_ctx_fn))
      with
      | [{ name = "x"; _ }] -> Lwt.return_unit
      | l ->
        Tezt.Test.fail "S_ctx_fn's call offers [%s], expected [x]"
          (String.concat "; " (List.map (fun (i : Editor.input) -> i.name) l)));
  Tezt.Test.run ()
