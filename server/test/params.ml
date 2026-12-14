(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2026 Inria

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

(* params/params.catala_en declares function parameters (x1, x2, ...), each
   used in one case: several rules, a rule, states, a sub-scope, a [let]. For
   every occurrence of a name, we check that:
   - go to definition (F12) gives its first occurrence, the declaration;
   - rename (F2) gives all its occurrences. *)

open Catala_utils
open Server_types
open Server_state

let dir = Filename.concat (Sys.getcwd ()) "params"
let file = Filename.concat dir "params.catala_en"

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

(* Positions of [name] in the file, in order, as (line, column) counted from 0
   like in LSP. Names are 2 letters and used only as parameters, so a plain
   text search is enough. *)
let occurrences name =
  String.split_on_char '\n' (File.contents file)
  |> List.mapi (fun l s ->
      List.init (max 0 (String.length s - 1)) (fun c -> l, c)
      |> List.filter (fun (_, c) -> String.sub s c 2 = name))
  |> List.concat

(* For each occurrence of [name]: the positions given by go to definition, and
   the ones rename would change *)
let definitions_and_renames name =
  let _, doc, _ = process () in
  let starts l =
    List.map (fun (r : Range.t) -> r.start.line, r.start.character) l
    |> List.sort compare
  in
  List.map
    (fun (line, character) ->
      let p = Linol_lwt.Position.create ~line ~character in
      ( Doc_queries.lookup_def ~doc_id:doc.document_id doc p
        |> Option.fold ~none:[] ~some:(List.map snd)
        |> starts,
        Doc_queries.lookup_occurences doc p
        |> Option.fold ~none:[] ~some:(fun m ->
            List.concat_map Range.Set.elements (Doc_id.Map.values m))
        |> starts ))
    (occurrences name)

let () =
  (* As the server sets them up *)
  ignore
    (Global.enforce_options
       ~path_rewrite:(fun rf -> (rf :> string))
       ~message_format:Lsp ());
  (* Fails at the first occurrence of [name] where F12 or F2 is wrong *)
  let check name =
    let occs = occurrences name in
    List.iter2
      (fun (line, col) (defs, renames) ->
        (* Go to definition gives only the declaration (the first occurrence) *)
        if defs <> [List.hd occs] then
          Tezt.Test.fail "wrong definition for %s at %d:%d" name (line + 1)
            (col + 1);
        (* Rename gives all the occurrences *)
        if renames <> occs then
          Tezt.Test.fail "wrong rename for %s at %d:%d" name (line + 1) (col + 1))
      occs
      (definitions_and_renames name)
  in
  Tezt.Test.register ~__FILE__ ~title:"parameters: definition and rename"
    ~tags:["unit"; "jump_table"] (fun () ->
      Lwt.return (List.iter check ["x1"; "x2"; "y2"; "x3"; "x4"; "x5"]));
  Tezt.Test.run ()
