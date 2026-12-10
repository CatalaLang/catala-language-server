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
let fn = t (TArrow ([int], int))
let name s = s, Pos.void

let fields l =
  List.fold_left
    (fun m (f, ty) -> StructField.Map.add (StructField.fresh (name f)) ty m)
    StructField.Map.empty l

let with_fn = StructName.fresh [] (name "With_fn"), fields ["f", fn]

let colour =
  ( EnumName.fresh [] (name "Colour"),
    List.fold_left
      (fun m (c, ty) ->
        EnumConstructor.Map.add (EnumConstructor.fresh (name c)) ty m)
      EnumConstructor.Map.empty
      ["Red", t (TLit TUnit); "Grey", int] )

(* By name, so that a case can take its own results or those of a later case. *)
let results_names = Hashtbl.create 17

let results_name s =
  match Hashtbl.find_opt results_names s with
  | Some n -> n
  | None ->
    let n = StructName.fresh [] (name s) in
    Hashtbl.add results_names s n;
    n

let results_of s = t (TStruct (results_name s))

type case = {
  scope : ScopeName.t;
  results : StructName.t * typ StructField.Map.t;
  inputs : Editor.input list;
}

let case ?(inputs = []) ?(context = []) s ~results =
  let input is_context (name, typ) = { Editor.name; typ; is_context } in
  {
    scope = ScopeName.fresh [] (name s);
    results = results_name s, fields results;
    inputs = List.map (input false) inputs @ List.map (input true) context;
  }

let fn_nowhere = case "Fn_nowhere" ~inputs:["x", int] ~results:["y", int]
let fn_in_inputs = case "Fn_in_inputs" ~inputs:["f", fn] ~results:["y", int]
let fn_in_outputs = case "Fn_in_outputs" ~inputs:["x", int] ~results:["g", fn]
let fn_in_both = case "Fn_in_both" ~inputs:["f", fn] ~results:["g", fn]

let fn_in_context =
  case "Fn_in_context"
    ~inputs:["x", int]
    ~context:["rate", fn]
    ~results:["y", int]

let fn_in_outputs_list =
  case "Fn_in_outputs_list"
    ~inputs:["x", int]
    ~results:["l", t (TArray (t (TStruct (fst with_fn))))]

let takes_fn_in_outputs =
  case "Takes_fn_in_outputs"
    ~inputs:["s", results_of "Fn_in_outputs"]
    ~results:["g", fn]

let takes_fn_in_both =
  case "Takes_fn_in_both"
    ~inputs:["s", results_of "Fn_in_both"]
    ~results:["g", fn]

let takes_itself =
  case "Takes_itself"
    ~inputs:["s", results_of "Takes_itself"]
    ~results:["y", int]

let takes_itself_fn_in_outputs =
  case "Takes_itself_fn_in_outputs"
    ~inputs:["s", results_of "Takes_itself_fn_in_outputs"]
    ~results:["g", fn]

(* [Gives_its_taker]'s results hold those of [Takes_gives_its_taker], which
   takes [Gives_its_taker]'s: no cycle for a call to [Gives_its_taker], which
   does not describe its results. *)
let gives_its_taker =
  case "Gives_its_taker"
    ~inputs:["x", int]
    ~results:["g", fn; "t", results_of "Takes_gives_its_taker"]

let takes_gives_its_taker =
  case "Takes_gives_its_taker"
    ~inputs:["s", results_of "Gives_its_taker"]
    ~results:["y", int]

let asserts_fn_in_outputs =
  case "Asserts_fn_in_outputs"
    ~inputs:["x", int]
    ~results:
      [
        "r", results_of "Fn_in_outputs";
        "g", fn;
        "y", int;
        "s", results_of "Fn_nowhere";
      ]

let cases =
  [
    fn_nowhere;
    fn_in_inputs;
    fn_in_outputs;
    fn_in_both;
    fn_in_context;
    fn_in_outputs_list;
    takes_fn_in_outputs;
    takes_fn_in_both;
    takes_itself;
    takes_itself_fn_in_outputs;
    gives_its_taker;
    takes_gives_its_taker;
    asserts_fn_in_outputs;
  ]

let decl_ctx =
  let info c =
    {
      in_struct_name = StructName.fresh [] (name "in");
      out_struct_name = fst c.results;
      out_struct_fields = ScopeVar.Map.empty;
      visibility = Public;
    }
  in
  {
    Program.empty_ctx with
    ctx_structs =
      StructName.Map.of_list (with_fn :: List.map (fun c -> c.results) cases);
    ctx_enums = EnumName.Map.singleton (fst colour) (snd colour);
    ctx_scopes =
      ScopeName.Map.of_list (List.map (fun c -> c.scope, info c) cases);
  }

let scope_inputs s =
  List.find_map
    (fun c -> if ScopeName.equal s c.scope then Some c.inputs else None)
    cases

type expected = Call | Literal | Refused

(* A scope's results, as an input and as an expected value. *)
let scope_table =
  [
    (*                             test editor  run with  assertion *)
    fn_nowhere,                    (Call,       Literal,  Literal);
    fn_in_inputs,                  (Literal,    Literal,  Literal);
    fn_in_outputs,                 (Call,       Refused,  Refused);
    fn_in_both,                    (Refused,    Refused,  Refused);
    fn_in_context,                 (Call,       Literal,  Literal);
    fn_in_outputs_list,            (Call,       Refused,  Refused);
    takes_fn_in_outputs,           (Call,       Refused,  Refused);
    takes_fn_in_both,              (Refused,    Refused,  Refused);
    takes_itself,                  (Literal,    Literal,  Literal);
    (* a call would hold another, without end *)
    takes_itself_fn_in_outputs,    (Refused,    Refused,  Refused);
    gives_its_taker,               (Call,       Refused,  Refused);
  ]
[@@ocamlformat "disable"]

(* type, enter in the test editor, enter in "run with", expect *)
let table =
  [
    "integer", int, true, true, true;
    "a function", fn, false, false, false;
    ( "a struct holding a function",
      t (TStruct (fst with_fn)),
      false,
      false,
      false );
    ( "an enum, a constructor without payload",
      t (TEnum (fst colour)),
      true,
      true,
      true );
  ]

let expected_to_string = function
  | Call -> "call"
  | Literal -> "literal"
  | Refused -> "refused"

let () =
  Tezt.Test.register ~__FILE__
    ~title:"what a user can enter, in each editor, or expect"
    ~tags:["unit"; "editor"] (fun () ->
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
    ~tags:["unit"; "editor"] (fun () ->
      let form editor struct_name =
        match
          Editor.representation (Editor.Input editor) decl_ctx ~scope_inputs
            struct_name
        with
        | Ok (Editor.Call _) -> Call
        | Ok Editor.Literal -> Literal
        | Error _ -> Refused
      in
      let asserted struct_name =
        match Editor.can_assert decl_ctx (TStruct struct_name, Pos.void) with
        | Ok () -> Literal
        | Error _ -> Refused
      in
      let check name struct_name expected =
        let got =
          ( form Test_editor struct_name,
            form Run_with struct_name,
            asserted struct_name )
        in
        if got = expected then None
        else
          let e, r, o = got in
          Some
            (Printf.sprintf "%s: test editor %s, run with %s, assertion %s" name
               (expected_to_string e) (expected_to_string r)
               (expected_to_string o))
      in
      let wrong =
        List.filter_map
          (fun (c, expected) ->
            check (ScopeName.to_string c.scope) (fst c.results) expected)
          scope_table
        @ Option.to_list
            (* no scope's results: a literal, whose fields decide; an expected
               value is checked whole *)
            (check "With_fn" (fst with_fn) (Literal, Literal, Refused))
      in
      if wrong <> [] then Tezt.Test.fail "%s" (String.concat "\n" wrong);
      Lwt.return_unit);
  Tezt.Test.register ~__FILE__
    ~title:"a call leaves out a context variable it cannot give"
    ~tags:["unit"; "editor"] (fun () ->
      match
        Editor.offered_inputs Test_editor decl_ctx ~scope_inputs
          fn_in_context.inputs
      with
      | [{ name = "x"; _ }] -> Lwt.return_unit
      | l ->
        Tezt.Test.fail "Fn_in_context's call offers [%s], expected [x]"
          (String.concat "; " (List.map (fun (i : Editor.input) -> i.name) l)));
  Tezt.Test.register ~__FILE__
    ~title:"an output it cannot expect is left without assertion"
    ~tags:["unit"; "editor"] (fun () ->
      let offered =
        Editor.offered_outputs decl_ctx
          (StructField.Map.bindings (snd asserts_fn_in_outputs.results))
        |> List.map (fun (f, _) -> StructField.to_string f)
        |> List.sort String.compare
      in
      if offered = ["s"; "y"] then Lwt.return_unit
      else
        Tezt.Test.fail "Asserts_fn_in_outputs offers [%s], expected [s; y]"
          (String.concat "; " offered));
  Tezt.Test.run ()
