(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2026 Inria, contributor:
   Romain Primet <romain.primet@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

(* In scope-calls/calls.catala_en, [Uses] takes a scope's results holding a
   function (a call), [Plain] an integer, [Apply] a function; [Uses] and
   [Plain] also have a context variable. Each [T_x] takes the results of
   [Forms.S_x], one case of [Editor.representation]; [Gives_x] gives them. *)

open Catala_utils
open Server_types
open Server_state

let dir = Filename.concat (Sys.getcwd ()) "scope-calls"
let file = Filename.concat dir "calls.catala_en"

let process () =
  (* Processing would start clerk itself, but fail that first time. *)
  if not (Sys.file_exists (Filename.concat dir "_build")) then
    if
      Sys.command (Printf.sprintf "cd %s && clerk start" (Filename.quote dir))
      <> 0
    then Tezt.Test.fail "clerk start failed in %s" dir;
  let doc_id = Doc_id.of_file file in
  let project_file, project, _ =
    Projects.find_or_populate_project ~on_error:ignore doc_id Projects.empty
  in
  let doc = make_document Saved doc_id project project_file in
  let get_module_content ~allow_notmodules ~is_stdlib options file =
    Surface.Parser_driver.load_module ~allow_notmodules ~is_stdlib options file
  in
  let resolve_file_content f = Global.FileName f in
  match
    Document_processing.process ~resolve_file_content ~get_module_content doc
  with
  | Valid (_, r) -> project, { doc with last_valid_result = Some r }, r
  | _ -> Tezt.Test.fail "%s does not compile" file

let listed_scopes editor =
  let project, _, r = process () in
  let params =
    {
      Catala_types_t.only = Some [`InputScope];
      path = Some file;
      for_editor = Some editor;
      no_variables = Some true;
    }
  in
  let get_prog _ = Lwt.return_some (r.prg, r.desugared) in
  let open Lwt.Syntax in
  let+ entrypoints = Entrypoints.list ~get_prog project params in
  List.filter_map
    (fun (e : Catala_types_t.entrypoint) ->
      match e.entrypoint with
      | `InputScope { scope; _ } -> Some scope
      | _ -> None)
    entrypoints
  |> List.sort String.compare

let run_with_lenses () =
  let _, doc, _ = process () in
  Option.value ~default:[] (Doc_queries.lookup_lenses doc)
  |> List.filter_map (fun (lens : Linol_lwt.CodeLens.t) ->
      match lens.command with
      | Some { command = "catala.openInputEditor"; arguments = Some [arg]; _ }
        ->
        Some Yojson.Safe.Util.(member "scope" arg |> to_string)
      | _ -> None)
  |> List.sort String.compare

let () =
  (* As the server sets them up *)
  ignore
    (Global.enforce_options
       ~path_rewrite:(fun rf -> (rf :> string))
       ~message_format:Lsp ());
  let check what got expected =
    if got <> expected then
      Tezt.Test.fail "%s lists [%s], expected [%s]" what
        (String.concat "; " got)
        (String.concat "; " expected)
  in
  Tezt.Test.register ~__FILE__ ~title:"pickers: what each editor can fill"
    ~tags:["unit"; "entrypoints"] (fun () ->
      let open Lwt.Syntax in
      let* got = listed_scopes `TestEditor in
      check "the test editor" got
        [
          "Gives_none";
          "Gives_out_fn";
          "Plain";
          "T_ctx_fn";
          "T_in_fn";
          "T_none";
          "T_out_fn";
          "Uses";
        ];
      let+ got = listed_scopes `RunWith in
      check "run with" got
        ["Gives_none"; "Gives_out_fn"; "Plain"; "T_ctx_fn"; "T_in_fn"; "T_none"]);
  Tezt.Test.register ~__FILE__ ~title:"lenses: what \"run with\" can fill"
    ~tags:["unit"; "lenses"] (fun () ->
      Lwt.return
        (check "the run-with lens" (run_with_lenses ())
           [
             "Gives_none";
             "Gives_out_fn";
             "Plain";
             "T_ctx_fn";
             "T_in_fn";
             "T_none";
           ]));
  Tezt.Test.run ()
