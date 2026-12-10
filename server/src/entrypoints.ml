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

open Catala_types_t
open Catala_utils
open Server_types

type input_var = string * Shared_ast.typ * bool (* true if optional *)
type output_var = string * Shared_ast.typ

type test_kind =
  | GUI of {
      tested_scope : Shared_ast.ScopeName.t;
      testing_scope : Shared_ast.ScopeName.t;
      title : string option;
      description : string option;
    }
  | Scope of Shared_ast.ScopeName.t

type entrypoint_kind =
  | Test of test_kind
  | NoInputScope of {
      scopename : Shared_ast.ScopeName.t;
      output_vars : output_var list;
    }
  | InputScope of {
      scopename : Shared_ast.ScopeName.t;
      input_vars : input_var list;
      output_vars : output_var list;
    }

type entrypoint = { path : Doc_id.t; pos : Pos.t; kind : entrypoint_kind }

let typ_to_json (decl_ctx : Shared_ast.decl_ctx) (typ : Shared_ast.typ) :
    Catala_types_t.typ =
  let open Shared_ast in
  let module O = Catala_types_t in
  let rec loop typ =
    match Mark.remove typ with
    | TLit TBool -> O.TBool
    | TLit TUnit -> O.TUnit
    | TLit TInt -> O.TInt
    | TLit TRat -> O.TRat
    | TLit TMoney -> O.TMoney
    | TLit TDate -> O.TDate
    | TLit TDuration -> O.TDuration
    | TArrow (tl, t) -> O.TArrow (List.map loop tl, loop t)
    | TTuple tl -> O.TTuple (List.map loop tl)
    | TStruct sname ->
      let strct = StructName.Map.find sname decl_ctx.ctx_structs in
      TStruct
        {
          struct_name = StructName.to_string sname;
          fields =
            StructField.Map.bindings strct
            |> List.map (fun (sf, ty) -> StructField.to_string sf, loop ty);
        }
    | TEnum ename ->
      let enum = EnumName.Map.find ename decl_ctx.ctx_enums in
      TEnum
        {
          enum_name = EnumName.to_string ename;
          constructors =
            EnumConstructor.Map.bindings enum
            |> List.map (fun (cstr, ty) ->
                let ty = loop ty in
                let ty = if ty = O.TUnit then None else Some ty in
                EnumConstructor.to_string cstr, ty);
          ctor_attrs = [];
          (* not populated: no current consumer on this path; see
             Test_case_parser_lib.enum_ctor_attrs for the testcase path *)
        }
    | TArray ty -> O.TArray (loop ty)
    | TOption ty -> O.TOption (loop ty)
    | TAbstract _ -> assert false
    | TLit TPos -> assert false
    | TDefault ty -> loop ty
    | TVar _ -> assert false
    | TForAll _ -> assert false
    | TError | TClosureEnv -> assert false
  in
  loop typ

let entrypoint_to_json ?(no_variables = false) (decl_ctx, { path; pos; kind }) :
    Catala_types_t.entrypoint =
  let scopename s = Shared_ast.ScopeName.to_string s in
  let opt_var f = if no_variables then None else Some (f ()) in
  let entrypoint_kind : entrypoint_kind -> Catala_types_t.entrypoint_kind =
    function
    | Test (GUI { tested_scope; testing_scope; title; description }) ->
      `Test
        (`GUI
           {
             scope_tested = Shared_ast.ScopeName.base tested_scope;
             scope = scopename testing_scope;
             title;
             description;
           })
    | Test (Scope scope) -> `Test (`Test { scope = scopename scope })
    | NoInputScope { scopename = scope; output_vars } ->
      `NoInputScope
        {
          scope = scopename scope;
          output_vars =
            (opt_var
            @@ fun () ->
            List.map
              (fun (name, typ) -> name, typ_to_json decl_ctx typ)
              output_vars);
        }
    | InputScope { scopename = scope; input_vars; output_vars } ->
      `InputScope
        {
          scope = scopename scope;
          input_vars =
            (opt_var
            @@ fun () ->
            List.map
              (fun (name, typ, b) -> name, (typ_to_json decl_ctx typ, b))
              input_vars);
          output_vars =
            (opt_var
            @@ fun () ->
            List.map
              (fun (name, typ) -> name, typ_to_json decl_ctx typ)
              output_vars);
        }
  in
  let proj_range { Linol_lsp.Types.Range.start; end_ } :
      Catala_types_t.vscode_range =
    let proj { Linol_lsp.Types.Position.line; character } :
        Catala_types_t.vscode_position =
      { line; character }
    in
    { start = proj start; end_ = proj end_ }
  in
  {
    Catala_types_t.path :> string;
    range = Utils.range_of_pos pos |> proj_range;
    entrypoint = entrypoint_kind kind;
  }

let editor_can_fill editor (desugared : Desugared.Ast.program) scope =
  let editor : Editor.t =
    match editor with `TestEditor -> Test_editor | `RunWith -> Run_with
  in
  match
    Shared_ast.ScopeName.Map.find_opt scope desugared.program_root.module_scopes
  with
  | Some sc -> Result.is_ok (Editor.can_test editor desugared sc)
  | None ->
    (* Hiding it would pass for "cannot fill". *)
    Format.kasprintf failwith "%s: scope %a missing from the desugared program"
      (Pos.to_string_short (Mark.get (Shared_ast.ScopeName.get_info scope)))
      Shared_ast.ScopeName.format scope

let editor_accepts editor desugared (e : entrypoint) =
  match e with
  | { kind = Test _; _ } -> false
  | { kind = NoInputScope { scopename; _ } | InputScope { scopename; _ }; _ } ->
    editor_can_fill editor desugared scopename

let list_file_entrypoints doc_id prg module_scopes : entrypoint list =
  let open Shared_ast in
  let open Scopelang.Ast in
  let path = doc_id in
  ScopeName.Map.fold
    (fun scopename sdecl acc ->
      let pos = Mark.get sdecl in
      let { scope_decl_name = _; scope_sig; _ } = Mark.remove sdecl in
      if Pos.has_attr pos Editor.TestUi then (
        let testing_scope = ScopeName.Map.find scopename module_scopes in
        match
          ScopeVar.Map.bindings testing_scope.Desugared.Ast.scope_sub_scopes
        with
        | [(_, tested_scope)] ->
          let title =
            Pos.get_attr pos (function
              | Editor.TestTitle s -> if s = "" then None else Some s
              | _ -> None)
          in
          let description =
            Pos.get_attr pos (function
              | Editor.TestDescription s -> if s = "" then None else Some s
              | _ -> None)
          in
          {
            path;
            pos;
            kind =
              Test
                (GUI
                   {
                     tested_scope;
                     testing_scope = scopename;
                     title;
                     description;
                   });
          }
          :: acc
        | subs ->
          Log.warn (fun m ->
              m
                "%a: not listed, a GUI test needs exactly one sub-scope (it \
                 has %d)"
                ScopeName.format scopename (List.length subs));
          acc)
      else if Pos.has_attr pos Test then
        { path; pos; kind = Test (Scope scopename) } :: acc
      else
        let input_vars, output_vars =
          ScopeVar.Map.fold
            (fun scope_var { svar_in_ty; svar_out_ty; svar_io }
                 (input_vars, output_vars) ->
              let is_output = Mark.remove svar_io.Desugared.Ast.io_output in
              let is_input, is_context =
                match Mark.remove svar_io.Desugared.Ast.io_input with
                | Catala_runtime.NoInput -> false, false
                | OnlyInput -> true, false
                | Reentrant -> true, true
              in
              let var_name = ScopeVar.to_string scope_var in
              let output_vars =
                if is_output then (var_name, svar_out_ty) :: output_vars
                else output_vars
              in
              let input_vars =
                if is_input then
                  (var_name, svar_in_ty, is_context) :: input_vars
                else input_vars
              in
              input_vars, output_vars)
            scope_sig ([], [])
        in
        if input_vars = [] then
          { path; pos; kind = NoInputScope { scopename; output_vars } } :: acc
        else
          {
            path;
            pos;
            kind = InputScope { scopename; input_vars; output_vars };
          }
          :: acc)
    prg.program_scopes []
  |> List.rev

let list
    ~(get_prog :
       Doc_id.t ->
       (Shared_ast.typed Scopelang.Ast.program * Desugared.Ast.program) option
       Lwt.t)
    (project : Projects.project)
    (params : Catala_types_t.entrypoints_params) :
    Catala_types_t.entrypoints Lwt.t =
  let open Lwt.Syntax in
  let { Catala_types_t.only; path; no_variables; for_editor } = params in
  let only = Option.value ~default:[] only in
  let path = Option.value ~default:project.project_dir path in
  let no_variables = Option.value ~default:false no_variables in
  let include_gui = only = [] || List.mem `GUI only in
  let include_test = only = [] || List.mem `Test only in
  let include_no_input = only = [] || List.mem `NoInputScope only in
  let include_input = only = [] || List.mem `InputScope only in
  let filter_entrypoint = function
    | { kind = Test (GUI _); _ } when not include_gui -> false
    | { kind = Test (Scope _); _ } when not include_test -> false
    | { kind = NoInputScope _; _ } when not include_no_input -> false
    | { kind = NoInputScope _; _ } when not include_no_input -> false
    | { kind = InputScope _; _ } when not include_input -> false
    | _ -> true
  in
  let* () =
    if not (Sys.file_exists path) then
      Format.ksprintf Lwt.fail_with
        "Given path '%s' is not a valid file or directory" path
    else Lwt.return_unit
  in
  let* files_and_prog =
    if not (Sys.is_directory path) then
      let doc_id = Doc_id.of_file path in
      let* prg = get_prog doc_id in
      match prg with
      | None -> Lwt.return_nil
      | Some (p, desugared) -> Lwt.return [doc_id, p, desugared]
    else
      let filtered_files =
        List.filter_map
          (fun ((doc_id : Doc_id.t), (project_file : Projects.project_file)) ->
            if
              String.starts_with ~prefix:path (doc_id :> string)
              && Projects.ScanItemFiles.is_empty project_file.including_files
            then (* is in tree & is not an included file *) Some doc_id
            else None)
          (Doc_id.Map.bindings project.project_files)
      in
      Lwt_list.filter_map_s
        (fun doc_id ->
          let* prg = get_prog doc_id in
          Lwt.return
            (Option.bind prg (fun (prg, desugared) ->
                 Some (doc_id, prg, desugared))))
        filtered_files
  in
  let entrypoints =
    List.concat_map
      (fun (doc_id, prg, (desugared : Desugared.Ast.program)) ->
        List.map (fun x -> prg.Scopelang.Ast.program_ctx, x)
        @@
        let entrypoints =
          list_file_entrypoints doc_id prg desugared.program_root.module_scopes
          |> List.filter filter_entrypoint
        in
        match for_editor with
        | Some editor ->
          List.filter (editor_accepts editor desugared) entrypoints
        | None -> entrypoints)
      files_and_prog
  in
  Lwt.return (List.map (entrypoint_to_json ~no_variables) entrypoints)
