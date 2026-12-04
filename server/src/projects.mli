(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2025 Inria, contributor:
   Vincent Botbol <vincent.botbol@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Server_types

module Scan_item : sig
  type t = Scan.item

  val compare : Scan.item -> Scan.item -> int
  val format : Format.formatter -> Scan.item -> unit
end

module ScanItemFiles : Set.S with type elt = Scan.item
module ModuleMap : Catala_utils.Map.S with type key = string

module Project_graph : sig
  type t
end

type project_file = {
  file : Scan.item;
  including_files : ScanItemFiles.t;
  used_by : ScanItemFiles.t;
}

type project_kind =
  | Clerk of {
      clerk_root_dir : string;
      clerk_config : Clerk_config.config_file;
    }
  | No_clerk

type project = {
  project_dir : string;
  project_kind : project_kind;
  project_files : project_file Doc_id.Map.t;
  project_include_dirs : Catala_utils.File.Set.t;
  project_stdlib : Catala_utils.Global.raw_file option;
  project_graph : Project_graph.t;
  known_modules : ScanItemFiles.t ModuleMap.t;
}

module Projects : Set.S with type elt = project

type projects = Projects.t
type t = projects
type error_handler = Doc_id.t * Linol_lwt.Range.t * Diagnostic.t -> unit

val empty : projects
val format_project : Format.formatter -> project -> unit
val format_projects : Format.formatter -> Projects.t -> unit
val lookup_project : Doc_id.t -> Projects.t -> Projects.elt option
val init : on_error:error_handler -> Linol_lwt.InitializeParams.t -> projects
val find_file_in_project : Doc_id.t -> project -> project_file option

val reload_project :
  on_error:error_handler -> project -> Projects.t -> project * Projects.t

val retrieve_include_dirs : Clerk_config.config_file -> Catala_utils.File.Set.t

exception Project_not_found

val find_or_populate_project :
  on_error:error_handler ->
  Doc_id.t ->
  Projects.t ->
  project_file * Projects.elt * [> `Changed of Projects.t | `Unchanged ]

type update_result = {
  projects : projects;
  project : project;
  possibly_affected_files : Doc_id.Set.t;
}

val update_project_file :
  ?project:project ->
  on_error:error_handler ->
  ignored_documents:Doc_id.Set.t ->
  Doc_id.doc_id ->
  projects ->
  update_result

val remove_project_file :
  on_error:error_handler -> Doc_id.doc_id -> project -> t -> update_result

val is_an_included_file : Doc_id.doc_id -> project -> bool
val including_files : Doc_id.doc_id -> project -> Doc_id.doc_id list
val included_files : Doc_id.doc_id -> project -> Doc_id.doc_id list

type Catala_utils.Pos.attr += TestUI
type Catala_utils.Pos.attr += TestDescription of string
type Catala_utils.Pos.attr += TestTitle of string

val editor_can_fill :
  Catala_types_t.editor ->
  Shared_ast.typed Scopelang.Ast.program ->
  Scopelang.Ast.scope_var_ty Shared_ast.ScopeVar.Map.t ->
  bool
(** Behind [list_entrypoints]'s [for_editor] and the "run with" lens. *)

val list_entrypoints :
  get_prog:
    (Doc_id.doc_id ->
    (Shared_ast.typed Scopelang.Ast.program
    * Desugared.Ast.scope Shared_ast.ScopeName.Map.t)
    option
    Lwt.t) ->
  project ->
  Catala_types_t.entrypoints_params ->
  Catala_types_t.entrypoint list Lwt.t
