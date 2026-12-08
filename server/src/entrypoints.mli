(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2026 Inria, contributor:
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

open Projects
open Server_types

val editor_can_fill :
  Catala_types_t.editor ->
  Desugared.Ast.program ->
  Shared_ast.ScopeName.t ->
  bool
(** Behind [list_entrypoints]'s [for_editor] and the "run with" lens. Fails on a
    scope that is not in the program's root module. *)

val list :
  get_prog:
    (Doc_id.doc_id ->
    (Shared_ast.typed Scopelang.Ast.program * Desugared.Ast.program) option
    Lwt.t) ->
  project ->
  Catala_types_t.entrypoints_params ->
  Catala_types_t.entrypoint list Lwt.t
