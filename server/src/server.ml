(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2024 Inria, contributor:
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

open Linol_lsp
open Catala_utils
open Server_types
open Lwt.Syntax
open Utils
module St = Server_state
module DQ = Doc_queries

(* Server state *)
let server_state : St.locked_server_state = St.make ()

let ( let*? ) v f =
  Lwt.bind v @@ function None -> Lwt.return_none | Some x -> f x

exception ServerError of string

let lookup_project ~on_error doc_id projects =
  match Projects.find_or_populate_project ~on_error doc_id projects with
  | file, project, `Unchanged -> (file, project), None
  | file, project, `Changed new_projects -> (file, project), Some new_projects

let set_log_level =
  let open Linol_lwt.TraceValues in
  function
  | None | Some Off ->
    Logs.app (fun m -> m "switching log level to [none]");
    Logs.set_level None
  | Some Messages ->
    Logs.set_level (Some App);
    Logs.app (fun m -> m "switching log level to [messages]")
  | Some Compact ->
    Logs.set_level (Some Info);
    Logs.app (fun m -> m "switching log level to [compact]")
  | Some Verbose ->
    Logs.set_level (Some Debug);
    Logs.app (fun m -> m "switching log level to [verbose]")

let scan_project_config =
  (* This defaults to false to prevent LSP-clients, such as eglot,
     from having to scan with no benefits *)
  ref false

let protect_project_not_found f =
  Lwt.catch f (function
    | Projects.Project_not_found -> Lwt.return_unit
    | e -> Lwt.fail e)

let protect_project_not_found_opt f =
  Lwt.catch f (function
    | Projects.Project_not_found ->
      Log.debug (fun m -> m "%s" __LOC__);
      Lwt.return_none
    | e -> Lwt.fail e)

let do_nothing () = Lwt.return_unit
let do_none () = Lwt.return_none

let check_ignore (uri : Doc_id.t) f t =
  let file = (uri :> File.t) in
  let _, p = File.path_to_list file in
  let* should_ignore =
    let is_hidden =
      List.exists
        (fun s -> String.length s > 0 && (s.[0] = '.' || s.[0] = '_'))
        p
    in
    if is_hidden then Lwt.return_true
    else
      let* is_in_included_dir =
        Server_state.use_now server_state
        @@ fun sstate ->
        match Projects.lookup_project uri sstate.projects with
        | None ->
          (* No project associated: allow it in case it's an orphan file *)
          Lwt.return_true
        | Some project ->
          Lwt.return
            (File.Set.mem (File.dirname file) project.project_include_dirs)
      in
      Lwt.return (not is_in_included_dir)
  in
  if should_ignore then begin
    Log.debug (fun m ->
        m "file %s ignored: either a hidden file or inside an ignored directory"
          file);
    f ()
  end
  else t ()

let retrieve_existing_document_if_ready doc_id server_state =
  protect_project_not_found_opt
  @@ fun () ->
  St.use_if_ready server_state
  @@ fun { open_documents; diagnostics; _ } ->
  match Doc_id.Map.find_opt doc_id open_documents with
  | None -> Lwt.return_none
  | Some doc -> Lwt.return_some (doc, diagnostics)

let retrieve_existing_document_when_ready doc_id server_state =
  protect_project_not_found_opt
  @@ fun () ->
  St.use_when_ready server_state
  @@ fun { open_documents; diagnostics; _ } ->
  match Doc_id.Map.find_opt doc_id open_documents with
  | None -> Lwt.return_none
  | Some doc -> Lwt.return_some (doc, diagnostics)

let retrieve_existing_document_now doc_id server_state =
  protect_project_not_found_opt
  @@ fun () ->
  St.use_now server_state
  @@ fun { open_documents; diagnostics; _ } ->
  match Doc_id.Map.find_opt doc_id open_documents with
  | None -> Lwt.return_none
  | Some doc -> Lwt.return_some (doc, diagnostics)

let retrieve_existing_document doc_id server_state =
  protect_project_not_found_opt
  @@ fun () ->
  St.use server_state
  @@ fun { open_documents; diagnostics; _ } ->
  match Doc_id.Map.find_opt doc_id open_documents with
  | None -> Lwt.return_none
  | Some doc -> Lwt.return_some (doc, diagnostics)

let unlocked_raw_send_all_diagnostics =
  let previous_faulty_documents = ref Doc_id.Set.empty in
  fun ?(all_files = false)
    ~(notify_back : Linol_lwt.Jsonrpc2.notify_back)
    (diags : diagnostic Range.Map.t Doc_id.Map.t)
  ->
    let send_diagnostics (doc_id, diags) =
      notify_back#set_uri (Doc_id.to_lsp_uri doc_id);
      notify_back#send_diagnostic diags
    in
    let needed_diagnostics =
      Doc_id.Map.filter
        (fun doc_id rmap ->
          (* We do not send empty diagnostics for file that weren't faulty -- it
             saves a communication *)
          if Range.Map.is_empty rmap && not all_files then
            Doc_id.Set.mem doc_id !previous_faulty_documents
          else true)
        diags
    in
    (* All diagnostics are considered: we only retain non-empty needed
       diagnostics *)
    previous_faulty_documents :=
      Doc_id.Map.to_seq needed_diagnostics
      |> Seq.filter_map (fun (doc_id, rmap) ->
          if Range.Map.is_empty rmap then None else Some doc_id)
      |> Doc_id.Set.of_seq;
    Doc_id.Map.fold
      (fun doc_id diags r ->
        let* () = r in
        let diags =
          List.map (fun (_, { diag; _ }) -> diag) (Range.Map.bindings diags)
        in
        send_diagnostics (doc_id, diags))
      needed_diagnostics Lwt.return_unit

let merge_diags new_diags diags =
  Doc_id.Map.union
    (fun _ new_diags old_diags ->
      Some
        (Range.Map.union
           (fun _ new_diag _ -> Some new_diag)
           new_diags old_diags))
    new_diags diags

let unlocked_send_all_diagnostics
    ?doc_id
    ?(all_files = false)
    ~(notify_back : Linol_lwt.Jsonrpc2.notify_back)
    { St.open_documents; diagnostics; _ } =
  let diags =
    match doc_id with
    | None -> Doc_id.Map.empty
    | Some doc_id -> Doc_id.Map.singleton doc_id Range.Map.empty
  in
  let all_diagnostics : diagnostic Range.Map.t Doc_id.Map.t =
    Doc_id.Map.fold
      (fun _doc_id doc_state acc ->
        let including_files_empty_diags =
          Projects.included_files _doc_id doc_state.St.project
          |> List.fold_left
               (fun m doc_id -> Doc_id.Map.add doc_id Range.Map.empty m)
               Doc_id.Map.empty
        in
        let diags = diagnostics in
        merge_diags (merge_diags acc diags) including_files_empty_diags)
      open_documents diags
  in
  unlocked_raw_send_all_diagnostics ~all_files ~notify_back all_diagnostics

let unlocked_process_document
    ?module_candidates
    document
    open_documents
    ~(get_module_content : Surface.Parser_driver.module_loading) :
    bool * St.document_state * diagnostics =
  Log.info (fun m ->
      m "Processing document %s" (document.St.document_id :> string));
  let resolve_file_content path =
    (* We provide the modified document's buffer states to the Catala parser in
       order not to trigger strange errors on modified documents. *)
    let doc_id = File.clean_path path |> Doc_id.of_file in
    let document =
      if Doc_id.equal document.document_id doc_id then Some document
      else Doc_id.Map.find_opt doc_id open_documents
    in
    match document with
    | None | Some { St.buffer_state = Saved; _ } ->
      Global.FileName (doc_id :> string)
    | Some { St.buffer_state = Modified { contents }; _ } ->
      Global.Contents (contents, (doc_id :> string))
  in
  let validation_result =
    Document_processing.process ~resolve_file_content ~get_module_content
      ?module_candidates document
  in
  let document = { document with last_result = Some validation_result } in
  let is_valid, document, diags =
    match validation_result with
    | Skipped -> false, document, Doc_id.Map.empty
    | Faulty diags -> false, document, diags
    | Partial (diags, result) ->
      begin if document.last_valid_result = None then
        (* If the document was never valid, a partial result is better than
           nothing... *)
        false, { document with last_valid_result = Some result }, diags
      else false, document, diags
      end
    | Valid (diags, result) ->
      let last_saved_intf =
        if document.buffer_state = Saved then Some result.sig_hash
        else document.last_saved_intf
      in
      let diags =
        if Doc_id.Map.is_empty diags then
          (* We need to put an empty singleton in diags, otherwise the
             underlying mechanism doesn't update the previous error... *)
          Doc_id.Map.singleton document.document_id Range.Map.empty
        else diags
      in
      ( true,
        { document with last_valid_result = Some result; last_saved_intf },
        diags )
  in
  (* (\* Uncomment to display all symbols as warnings *\) *)
  (* let diags = *)
  (*   let extra_diags = *)
  (*     Doc_queries.all_symbols_as_warning document.document_id validation_result *)
  (*   in *)
  (*   Doc_id.Map.union *)
  (*     (fun _ l r -> Some (Range.Map.union (fun _ _ r -> Some r) l r)) *)
  (*     diags extra_diags *)
  (* in *)
  is_valid, document, diags

let make_error_handler () =
  let m = ref Doc_id.Map.empty in
  ( m,
    fun (doc_id, range, diag) ->
      m :=
        Doc_id.Map.add doc_id
          (Range.Map.singleton range { range; lsp_error = None; diag })
          !m )

let add_diagnostics ({ St.diagnostics; _ } as server_state) new_diags =
  St.{ server_state with diagnostics = merge_diags new_diags diagnostics }

let load_module_candidates ~get_module_content (project : Projects.project) =
  let includes =
    File.Set.elements project.project_include_dirs |> List.map Global.raw_file
  in
  Surface.Parser_driver.load_included_modules Global.options ~includes
    ~stdlib:project.project_stdlib ~load_module:get_module_content ()

let process_affected_files
    project
    possibly_affected_files
    ~module_candidates
    server_state =
  let open_documents = server_state.St.open_documents in
  let diagnostics, new_open_documents =
    Doc_id.Set.fold
      (fun doc_id (diagnostics, new_open_documents) ->
        (* Affected files are necessarily present in the project *)
        let project_file =
          Option.get @@ Projects.find_file_in_project doc_id project
        in
        let document =
          match Doc_id.Map.find_opt doc_id open_documents with
          | None -> St.make_document St.Saved doc_id project project_file
          | Some document -> document
        in
        let new_open_documents =
          Doc_id.Map.add doc_id document new_open_documents
        in
        if Projects.is_an_included_file doc_id project then
          (* We do not process included files or unsaved file *)
          diagnostics, new_open_documents
        else
          let _processed_file, document, new_diags =
            let get_module_content =
              Server_state.get_module_content server_state
            in
            unlocked_process_document ~get_module_content document
              ~module_candidates open_documents
          in
          let is_empty =
            Doc_id.Map.is_empty new_diags
            || Doc_id.Map.for_all (fun _ rm -> Range.Map.is_empty rm) new_diags
          in
          let new_diags =
            if is_empty then
              Doc_id.Map.add document.document_id Range.Map.empty diagnostics
            else merge_diags new_diags diagnostics
          in
          new_diags, new_open_documents)
      possibly_affected_files
      (Doc_id.Map.empty, open_documents)
  in
  let new_server_state =
    { server_state with St.open_documents = new_open_documents }
  in
  diagnostics, new_server_state

let process_document_dependencies
    ~on_error
    doc_id
    (document : St.document_state)
    ~module_candidates
    ({ St.projects; open_documents; _ } as server_state) :
    diagnostics * St.server_state =
  (* Check project files for potential errors *)
  let () =
    Log.debug (fun m ->
        m "File %a modified, checking project" Doc_id.format doc_id)
  in
  let ignored_documents =
    Doc_id.Map.fold
      (fun doc_id { St.buffer_state; _ } s ->
        if buffer_state <> Saved then Doc_id.Set.add doc_id s else s)
      open_documents Doc_id.Set.empty
  in
  let { Projects.project; projects; possibly_affected_files } =
    Projects.update_project_file ~on_error ~ignored_documents
      ~project:document.project doc_id projects
  in
  Log.debug (fun m ->
      match Doc_id.Set.elements possibly_affected_files with
      | [] -> ()
      | l ->
        m "Files to reprocess: %a"
          Format.(
            pp_print_list ~pp_sep:pp_print_space (fun fmt (s : Doc_id.t) ->
                pp_print_string fmt (s :> string)))
          l);
  let new_server_state = { server_state with projects } in
  let diagnostics, new_server_state =
    process_affected_files project possibly_affected_files ~module_candidates
      new_server_state
  in
  diagnostics, new_server_state

(* FIXME: projects errors (e.g., ambiguous module usage) will be discarded when
   reprocessing a file as we do not pass through the dependency check. *)
let unlocked_process_file
    buffer_state
    doc_id
    ({ St.projects; open_documents; diagnostics; module_cache } as sstate) :
    St.server_state =
  let doc_errors, on_error = make_error_handler () in
  let document, projects, prev_sig_hash =
    Doc_id.Map.find_opt doc_id open_documents
    |> function
    | Some document ->
      { document with buffer_state }, projects, document.last_saved_intf
    | None ->
      let (project_file, project), new_projects_opt =
        lookup_project ~on_error doc_id projects
      in
      let projects = Option.value ~default:projects new_projects_opt in
      St.make_document buffer_state doc_id project project_file, projects, None
  in
  let get_module_content = Server_state.get_module_content sstate in
  let module_candidates =
    load_module_candidates ~get_module_content document.project
  in
  let is_valid, new_document, document_diagnostics =
    unlocked_process_document ~module_candidates ~get_module_content
      { document with buffer_state }
      open_documents
  in
  let is_fully_saved, document_diagnostics =
    match
      (* ignore other including files*)
      Projects.ScanItemFiles.choose_opt document.project_file.including_files
    with
    | None -> buffer_state = St.Saved, document_diagnostics
    | Some { Scan.file_name; _ } ->
      (* If we are considering an included file, add an empty diag to other
         included file to reset their diagnostics. *)
      let included_files =
        Projects.included_files (Doc_id.of_file file_name) document.project
      in
      let included_files_empty_diags =
        List.map (fun f -> f, Range.Map.empty) included_files
      in
      let all_documents_saved =
        buffer_state = St.Saved
        && List.filter_map
             (fun doc_id -> Doc_id.Map.find_opt doc_id open_documents)
             included_files
           |> List.for_all (function
             | { St.buffer_state = Saved; _ } -> true
             | _ -> false)
      in
      ( all_documents_saved,
        merge_diags document_diagnostics
          (Doc_id.Map.of_list included_files_empty_diags) )
  in
  let has_interface_changed =
    match prev_sig_hash, new_document.last_saved_intf with
    | Some h, Some h' -> h <> h'
    | _ -> true
  in
  let should_process_dependencies =
    is_fully_saved && is_valid && !scan_project_config && has_interface_changed
  in
  let new_server_state =
    (* Update server state with the new processed document : we will add updated
       diagnostics later on *)
    let open_documents =
      Doc_id.Map.add new_document.document_id new_document open_documents
    in
    { St.projects; open_documents; diagnostics; module_cache }
  in
  let new_diagnostics, new_server_state =
    if should_process_dependencies then
      let other_diagnostics, new_server_state =
        process_document_dependencies ~on_error doc_id new_document
          ~module_candidates new_server_state
      in
      other_diagnostics, new_server_state
    else document_diagnostics, new_server_state
  in
  let diagnostics =
    let new_diagnostics = merge_diags !doc_errors new_diagnostics in
    Doc_id.Map.union
      (fun _doc_id new_diag _ -> Some new_diag)
      new_diagnostics diagnostics
  in
  { new_server_state with diagnostics }

let process_saved_file ~notify_back server_state doc_id =
  St.use_and_update server_state
  @@ fun unlocked_server_state ->
  let new_state = unlocked_process_file St.Saved doc_id unlocked_server_state in
  let* () = unlocked_send_all_diagnostics ~doc_id ~notify_back new_state in
  (* Invalidate the cache *)
  Server_state.unload_module_content new_state doc_id;
  Lwt.return new_state

let server_initialized, resolve_init =
  let w, r = Lwt.wait () in
  let w =
    let* () = w in
    Log.info (fun m -> m "Server initialized");
    Lwt.return_unit
  in
  w, r

let ongoing_project_scan = ref false

let dependency_pos (pos : Pos.t) : Catala_types_t.dependency_pos =
  {
    file = Pos.get_file pos;
    start =
      { line = Pos.get_start_line pos; character = Pos.get_start_column pos };
    end_ = { line = Pos.get_end_line pos; character = Pos.get_end_column pos };
  }

module Dep_graph (G : Graph.Sig.G with type E.label = Pos.t) = struct
  let to_atd (format : Format.formatter -> G.V.t -> unit) (g : G.t) :
      Catala_types_t.dependency_graph =
    let nodes =
      G.fold_vertex
        (fun v acc ->
          (string_of_int (G.V.hash v), Format.asprintf "%a" format v) :: acc)
        g []
    in
    let edges =
      G.fold_edges_e
        (fun e acc ->
          {
            Catala_types_t.from_ = G.V.hash (G.E.src e);
            to_ = G.V.hash (G.E.dst e);
            pos = dependency_pos (G.E.label e);
          }
          :: acc)
        g []
    in
    { Catala_types_t.nodes; edges }
end

module Scope_graph = Dep_graph (Scopelang.Dependency.SDependencies)
module Type_graph = Dep_graph (Scopelang.Dependency.TDependencies)
module Var_graph = Dep_graph (Desugared.Dependency.ScopeDependencies)

let format_scope_vertex ppf : Scopelang.Dependency.vertex -> unit = function
  | Scope (s, _) -> Shared_ast.ScopeName.format ppf s
  | Topdef t -> Shared_ast.TopdefName.format ppf t

let intra_scope_graphs ~whole_program (desugared : Desugared.Ast.program) =
  let graphs_of_modul (m : Desugared.Ast.modul) =
    Shared_ast.ScopeName.Map.bindings m.module_scopes
    |> List.map (fun (name, scope) ->
        ( Shared_ast.ScopeName.to_string name,
          Desugared.Dependency.build_scope_dependencies scope
          |> Var_graph.to_atd Desugared.Dependency.Vertex.format ))
  in
  let modules =
    if not whole_program then []
    else
      Shared_ast.ModuleName.Map.fold
        (fun _ m acc -> graphs_of_modul m @ acc)
        desugared.program_modules []
  in
  graphs_of_modul desugared.program_root @ modules

let whole_program_module_loading () : Surface.Parser_driver.module_loading =
  let cache = Hashtbl.create 16 in
  fun ~allow_notmodules ~is_stdlib options file ->
    match Hashtbl.find_opt cache file with
    | Some content -> content
    | None ->
      let content =
        Surface.Parser_driver.load_module ~allow_notmodules ~is_stdlib options
          file
      in
      Hashtbl.replace cache file content;
      content

let whole_program_result document : Server_state.valid_result option =
  let resolve_file_content path = Global.FileName (File.clean_path path) in
  let get_module_content = whole_program_module_loading () in
  let result =
    Document_processing.process ~whole_program:true ~get_module_content
      ~resolve_file_content document
  in
  match result with
  | Server_state.Valid (_, r) | Server_state.Partial (_, r) -> Some r
  | Server_state.Skipped | Server_state.Faulty _ -> None

let dependency_graphs_of
    (kinds : Catala_types_t.dependency_kind list)
    ~whole_program
    (desugared : Desugared.Ast.program)
    (prg : Shared_ast.typed Scopelang.Ast.program) :
    Catala_types_t.dependency_graphs =
  let when_wanted kind f = if List.mem kind kinds then Some (f ()) else None in
  {
    intra_scopes =
      when_wanted `IntraScopes (fun () ->
          intra_scope_graphs ~whole_program desugared);
    inter_scopes =
      when_wanted `InterScopes (fun () ->
          Scopelang.Dependency.build_program_dep_graph prg
          |> Scope_graph.to_atd format_scope_vertex);
    types =
      when_wanted `Types (fun () ->
          Scopelang.Dependency.build_type_graph prg.program_ctx.ctx_structs
            prg.program_ctx.ctx_enums
          |> Type_graph.to_atd Shared_ast.TypeIdent.format);
  }

let dependency_graph_json ~kinds ~whole_program document desugared prg =
  let saved = Global.options.whole_program in
  Fun.protect
    ~finally:(fun () -> ignore (Global.enforce_options ~whole_program:saved ()))
    (fun () ->
      ignore (Global.enforce_options ~whole_program ());
      let programs =
        if not whole_program then Some (desugared, prg)
        else
          Option.map
            (fun (r : Server_state.valid_result) -> r.desugared, r.prg)
            (whole_program_result document)
      in
      Option.map
        (fun (desugared, prg) ->
          let buf = Buffer.create 1024 in
          Catala_types_j.write_dependency_graphs buf
            (dependency_graphs_of kinds ~whole_program desugared prg);
          Yojson.Safe.from_string ~buf (Buffer.contents buf))
        programs)

class catala_lsp_server =
  let open Linol_lwt in
  object (self)
    inherit Linol_lwt.Jsonrpc2.server as super
    method spawn_query_handler = Lwt.async

    val mutable initialize_params : InitializeParams.t =
      (* Placeholder overwrote in [on_req_initialize] *)
      InitializeParams.create ~capabilities:(ClientCapabilities.create ()) ()

    (* Extra-configurations *)
    method! config_code_action_provider = `Bool false
    method! config_completion = Some (CompletionOptions.create ())
    method! config_definition = Some (`Bool true)
    method! config_hover = Some (`Bool true)
    method! config_symbol = Some (`Bool false)

    method! config_code_lens_options : CodeLensOptions.t option =
      Some { resolveProvider = Some true; workDoneProgress = None }

    method private config_workspace_symbol = `Bool false
    method private config_declaration = Some (`Bool true)
    method private config_references = Some (`Bool true)
    method private config_type_definition = Some (`Bool true)
    method private config_rename = Some (`Bool true)

    method! config_sync_opts =
      (* configure how sync happens *)
      let change = TextDocumentSyncKind.Incremental in
      TextDocumentSyncOptions.create ~openClose:true ~change
        ~save:(`SaveOptions (SaveOptions.create ~includeText:false ()))
        ()

    method! on_req_initialize ~notify_back:_ (i : InitializeParams.t) :
        InitializeResult.t t =
      Logs.app (fun m -> m "Starting lsp server");
      initialize_params <- i;
      let sync_opts = self#config_sync_opts in
      let capabilities =
        ServerCapabilities.create
          ?codeLensProvider:self#config_code_lens_options
          ~codeActionProvider:self#config_code_action_provider
          ~executeCommandProvider:
            (ExecuteCommandOptions.create ~commands:self#config_list_commands ())
          ~documentFormattingProvider:(`Bool true)
          ?completionProvider:self#config_completion
          ?definitionProvider:self#config_definition
          ?declarationProvider:self#config_declaration
          ?referencesProvider:self#config_references
          ?hoverProvider:self#config_hover
          ?inlayHintProvider:self#config_inlay_hints
          ?documentSymbolProvider:self#config_symbol
          ?renameProvider:self#config_rename
          ~textDocumentSync:(`TextDocumentSyncOptions sync_opts)
          ~workspaceSymbolProvider:self#config_workspace_symbol
          ?typeDefinitionProvider:self#config_type_definition ()
      in
      Lwt.return (InitializeResult.create ~capabilities ())

    method private process_saved_document
        ~(notify_back : Linol_lwt.Jsonrpc2.notify_back) (doc_id : Doc_id.t) =
      let* () = server_initialized in
      check_ignore doc_id do_nothing
      @@ fun () ->
      protect_project_not_found
      @@ fun () -> process_saved_file ~notify_back server_state doc_id

    method on_notif_doc_did_open ~notify_back d ~content:_ =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri d.uri in
      check_ignore doc_id do_nothing
      @@ fun () ->
      protect_project_not_found
      @@ fun () ->
      St.use_and_update server_state
      @@ fun ({ open_documents; _ } as sstate) ->
      if Doc_id.Map.mem doc_id open_documents then
        (* Document exists: it should have been processed, do nothing. *)
        Lwt.return sstate
      else
        let new_state = unlocked_process_file St.Saved doc_id sstate in
        let* () =
          unlocked_send_all_diagnostics ~doc_id ~notify_back new_state
        in
        (* Invalidate the cache *)
        Server_state.unload_module_content new_state doc_id;
        Lwt.return new_state

    method private document_changed ~notify_back ~new_contents doc_id =
      let* () = server_initialized in
      check_ignore doc_id do_nothing
      @@ fun () ->
      protect_project_not_found
      @@ fun () ->
      notify_back#set_uri (Doc_id.to_lsp_uri doc_id);
      St.delayed_update doc_id server_state
      @@ fun state ->
      let new_state =
        unlocked_process_file
          (St.Modified { contents = new_contents })
          doc_id state
      in
      let* () = unlocked_send_all_diagnostics ~doc_id ~notify_back new_state in
      Lwt.return new_state

    method on_notif_doc_did_change ~notify_back d
        (_c : TextDocumentContentChangeEvent.t list) ~old_content:_
        ~new_content:new_contents =
      let* () = server_initialized in
      self#document_changed ~notify_back ~new_contents (Doc_id.of_lsp_uri d.uri)

    method! on_notif_doc_did_save ~notify_back d =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri d.textDocument.uri in
      self#process_saved_document ~notify_back doc_id

    method private on_doc_delete ~notify_back (doc_id : Doc_id.doc_id) =
      let* () = server_initialized in
      check_ignore doc_id do_nothing
      @@ fun () ->
      protect_project_not_found
      @@ fun () ->
      St.use_and_update server_state
      @@ fun ({ projects; open_documents; module_cache; diagnostics = _ } as
              sstate)
      ->
      (* Invalidate the cache *)
      Server_state.unload_module_content sstate doc_id;
      let doc_errors, on_error = make_error_handler () in
      match Projects.lookup_project doc_id projects with
      | None ->
        (* Shouldn't happen but nothing to do otherwise *)
        Lwt.return sstate
      | Some project ->
        let { Projects.projects; project; possibly_affected_files } =
          Projects.remove_project_file ~on_error doc_id project projects
        in
        let get_module_content = Server_state.get_module_content sstate in
        let module_candidates =
          load_module_candidates ~get_module_content project
        in
        let new_diagnostics, new_server_state =
          process_affected_files project possibly_affected_files
            ~module_candidates sstate
        in
        let diagnostics =
          let existing_diagnostics =
            Doc_id.Map.remove doc_id new_server_state.diagnostics
          in
          let new_diagnostics = merge_diags !doc_errors new_diagnostics in
          Doc_id.Map.union
            (fun _doc_id new_diag _ -> Some new_diag)
            new_diagnostics existing_diagnostics
        in
        let new_open_documents = Doc_id.Map.remove doc_id open_documents in
        let new_state =
          {
            St.projects;
            open_documents = new_open_documents;
            module_cache;
            diagnostics;
          }
        in
        let* () = unlocked_send_all_diagnostics ~notify_back new_state in
        Lwt.return new_state

    method private on_notif_did_change_watched_files ~notify_back changes =
      (* Triggers even on save *)
      let* () = server_initialized in
      let process_change (doc_id, type_) =
        match type_ with
        | FileChangeType.Created | Changed ->
          self#process_saved_document ~notify_back doc_id
        | Deleted -> self#on_doc_delete ~notify_back doc_id
      in
      let* changes =
        Lwt_list.filter_map_s
          (fun { FileEvent.uri; type_ } ->
            let doc_id = Doc_id.of_lsp_uri uri in
            check_ignore doc_id
              (fun () -> Lwt.return_none)
              (fun () -> Lwt.return_some (doc_id, type_)))
          changes
      in
      let len_changes = List.length changes in
      let rescan_threshold = 5 in
      if len_changes >= rescan_threshold then (
        (* When a lot file changes (e.g., git checkout), best is to
           trigger a full rescan to avoid redondant document
           processing *)
        Log.info (fun m ->
            m "too many watched files changes: triggering a full rescan");
        self#rescan_projects ~notify_back ())
      else Lwt_list.iter_p process_change changes

    method private scan_projects ~(notify_back : Jsonrpc2.notify_back) sstate =
      ongoing_project_scan := true;
      Lwt.finalize
        (fun () ->
          let () = Server_state.reset_module_contents sstate in
          let errors, on_error = make_error_handler () in
          let projects = Projects.init ~on_error initialize_params in
          let* () = unlocked_raw_send_all_diagnostics ~notify_back !errors in
          let all_files =
            Projects.Projects.fold
              (fun (project : Projects.project) acc ->
                Doc_id.Map.union (fun _ l _ -> Some l) project.project_files acc)
              projects Doc_id.Map.empty
          in
          let nb_files = Doc_id.Map.cardinal all_files in
          let* _, (diagnostics, open_documents) =
            Utils.with_progress ~notify_back ~label:"Catala project scan"
              ~total:nb_files (fun tick ->
                Projects.Projects.fold
                  (fun project acc ->
                    let get_module_content =
                      Server_state.get_module_content sstate
                    in
                    let module_candidates =
                      load_module_candidates ~get_module_content project
                    in
                    Doc_id.Map.fold
                      (fun doc_id _ r ->
                        let* n, (diagnostics, documents) = r in
                        let* () =
                          tick
                            ~message:(Format.asprintf "%a" Doc_id.format doc_id)
                        in
                        let acc =
                          if Projects.is_an_included_file doc_id project then
                            (* We do not consider included files *)
                            diagnostics, documents
                          else
                            (* Affected files are necessarily present in the project *)
                            let project_file =
                              Option.get
                              @@ Projects.find_file_in_project doc_id project
                            in
                            let document =
                              match Doc_id.Map.find_opt doc_id documents with
                              | None ->
                                St.make_document St.Saved doc_id project
                                  project_file
                              | Some document -> document
                            in
                            let _is_valid, document, document_diagnostics =
                              let get_module_content =
                                Server_state.get_module_content sstate
                              in
                              unlocked_process_document ~get_module_content
                                ~module_candidates document documents
                            in
                            let new_diagnostics =
                              merge_diags document_diagnostics diagnostics
                            in
                            ( new_diagnostics,
                              Doc_id.Map.add doc_id document documents )
                        in
                        Lwt.return (succ n, acc))
                      project.project_files acc)
                  projects
                  (Lwt.return (0, (Doc_id.Map.empty, Doc_id.Map.empty))))
          in
          let sstate =
            {
              St.projects;
              open_documents;
              module_cache = sstate.module_cache;
              diagnostics;
            }
          in
          (* [all_files] resets every existing diagnostics to clear them up *)
          let* () =
            unlocked_send_all_diagnostics ~all_files:true ~notify_back sstate
          in
          Lwt.return (projects, sstate))
        (fun () ->
          ongoing_project_scan := false;
          Lwt.return_unit)

    method! on_notification_unhandled ~notify_back (n : Client_notification.t) =
      match n with
      | SetTrace params ->
        set_log_level (Some params.value);
        Lwt.return_unit
      | UnknownNotification notif ->
        let json = Linol.Jsonrpc.Notification.yojson_of_t notif in
        Log.warn (fun m -> m "unknown notification: %a" Yojson.Safe.pp json);
        Lwt.return_unit
      | DidChangeWatchedFiles { changes } ->
        self#on_notif_did_change_watched_files ~notify_back changes
      | Initialized ->
        let* () =
          let* project_scanning_enabled =
            lookup_catala_enable_project_scan ~notify_back
          in
          Lwt.return
          @@
          match project_scanning_enabled with
          | None -> scan_project_config := true
          | Some b -> scan_project_config := b
        in
        let* () =
          let* available =
            Utils.check_catala_format_availability ~notify_back
          in
          if available then Lwt.return_unit
          else
            let* () =
              Utils.send_notification ~type_:MessageType.Warning ~notify_back
                "Could not find 'catala-format', code formatting is unavailable.\n\
                 Follow the instructions in the \
                 [README](https://github.com/CatalaLang/catala-language-server?tab=readme-ov-file#code-formatting) \
                 to setup code formatting."
            in
            Lwt.return_unit
        in
        set_log_level initialize_params.trace;
        St.use_and_update_now server_state
        @@ fun sstate ->
        let is_eglot =
          match initialize_params.clientInfo with
          | Some { name = "Eglot"; _ } -> true
          | None -> false
          | _ -> false
        in
        let* projects, sstate =
          if is_eglot then
            (* We scan the project even when [!scan_project_config] is
               set to false as the vscode extension list entrypoints
               which ends up in a less-verbose scanning anyway. *)
            let errors, on_error = make_error_handler () in
            let projects = Projects.init ~on_error initialize_params in
            let* () = unlocked_raw_send_all_diagnostics ~notify_back !errors in
            let sstate = { sstate with projects } in
            Lwt.return (projects, sstate)
          else self#scan_projects ~notify_back sstate
        in
        let sstate = { sstate with projects } in
        Lwt.wakeup resolve_init ();
        Lwt.return sstate
      | _ -> Lwt.return_unit

    method private exceptions_at (params : Yojson.Safe.t option) :
        Yojson.Safe.t Lwt.t =
      let* () = server_initialized in
      St.use_when_ready server_state
      @@ fun { open_documents; _ } ->
      Lwt.catch
        (fun () ->
          match params with
          | None -> Lwt.return `Null
          | Some json -> (
            let uri = Yojson.Safe.Util.(json |> member "uri" |> to_string) in
            let position_json = Yojson.Safe.Util.(json |> member "position") in
            let line =
              Yojson.Safe.Util.(position_json |> member "line" |> to_int)
            in
            let character =
              Yojson.Safe.Util.(position_json |> member "character" |> to_int)
            in
            let doc_id = Doc_id.of_lsp_uri (Uri0.of_string uri) in
            match Doc_id.Map.find_opt doc_id open_documents with
            | None -> Lwt.return `Null
            | Some doc ->
              let pos = Linol_lwt.Position.create ~line ~character in
              Lwt.return
                (Option.value ~default:`Null (DQ.exceptions_at doc pos))))
        (fun exn ->
          Log.err (fun m ->
              m "catala.exceptionsAt failed: %s" (Printexc.to_string exn));
          Lwt.return `Null)

    method private dependency_graph (params : Yojson.Safe.t option) :
        Yojson.Safe.t Lwt.t =
      let* () = server_initialized in
      St.use_when_ready server_state
      @@ fun { open_documents; _ } ->
      Lwt.catch
        (fun () ->
          match params with
          | None -> Lwt.return `Null
          | Some json -> (
            let { Catala_types_t.uri; kinds; whole_program } =
              Yojson.Safe.to_string json
              |> Catala_types_j.dependency_graph_params_of_string
            in
            let kinds =
              Option.value kinds ~default:[`IntraScopes; `InterScopes; `Types]
            in
            let whole_program = Option.value whole_program ~default:false in
            let doc_id = Doc_id.of_lsp_uri (Uri0.of_string uri) in
            match Doc_id.Map.find_opt doc_id open_documents with
            | Some
                ({ last_valid_result = Some { prg; desugared; _ }; _ } as
                 document) -> (
              match
                dependency_graph_json ~kinds ~whole_program document desugared
                  prg
              with
              | Some json -> Lwt.return json
              | None ->
                Log.err (fun m ->
                    m "catala.dependencyGraph: whole-program processing failed");
                Lwt.return `Null)
            | _ -> Lwt.return `Null))
        (fun exn ->
          Log.err (fun m ->
              m "catala.dependencyGraph failed: %s" (Printexc.to_string exn));
          Lwt.return `Null)

    method private get_trace_assert (params : Yojson.Safe.t option) :
        Yojson.Safe.t Lwt.t =
      Lwt.catch
        (fun () ->
          match params with
          | None -> Lwt.return `Null
          | Some json -> (
            let clerk_toml_dir =
              Yojson.Safe.Util.(json |> member "clerk_toml_dir" |> to_string)
            in
            (* [process_clerk_toml] only absorbs [Message.CompilerError]: a
               missing or unreadable directory still raises [Sys_error]. *)
            match process_clerk_toml clerk_toml_dir with
            | None -> Lwt.return `Null
            | Some (config, _) ->
              Lwt.return
              @@ Option.fold ~none:(`Bool false)
                   ~some:(fun b -> `Bool b)
                   config.global.check_trace_assertion))
        (fun exn ->
          Log.err (fun m ->
              m "catala.getTraceAssert failed: %s" (Printexc.to_string exn));
          Lwt.return `Null)

    method private list_entrypoints (params : Yojson.Safe.t option) :
        Yojson.Safe.t Lwt.t =
      let* () = server_initialized in
      St.use_when_ready server_state
      @@ fun ({ projects; open_documents; _ } as sstate) ->
      let open Projects in
      Lwt.catch
        (fun () ->
          let params =
            Option.map
              (fun json ->
                Yojson.Safe.to_string json
                |> Catala_types_j.entrypoints_params_of_string)
              params
            |> Option.value
                 ~default:
                   {
                     Catala_types_t.only = None;
                     path = None;
                     no_lambdas = None;
                     no_variables = None;
                   }
          in
          let all_projects = Projects.elements projects in
          let* entrypoint_list =
            Lwt_list.map_s
              (fun project ->
                let get_prog doc_id =
                  Doc_id.Map.find_opt doc_id open_documents
                  |> function
                  | Some { last_valid_result = Some { prg; desugared; _ }; _ }
                    ->
                    Lwt.return_some (prg, desugared.program_root.module_scopes)
                  | _ -> (
                    let*? project_file =
                      Lwt.return
                        (Doc_id.Map.find_opt doc_id project.project_files)
                    in
                    let resolve_file_content path =
                      Global.FileName (File.clean_path path)
                    in
                    let document =
                      St.make_document St.Saved doc_id project project_file
                    in
                    let validation_result =
                      let get_module_content =
                        Server_state.get_module_content sstate
                      in
                      Document_processing.process ~get_module_content
                        ~resolve_file_content document
                    in
                    match validation_result with
                    | Skipped | Faulty _ | Partial _ -> Lwt.return_none
                    | Valid (_, r) ->
                      Lwt.return_some
                        (r.prg, r.desugared.program_root.module_scopes))
                in
                list_entrypoints ~get_prog project params)
              all_projects
          in
          let buf = Buffer.create 1024 in
          let convert_to_json epl =
            Catala_types_j.write_entrypoints buf epl;
            Yojson.Safe.from_string ~buf (Buffer.contents buf)
          in
          Lwt.return (convert_to_json (List.concat entrypoint_list)))
        (fun exn ->
          Log.err (fun m ->
              m "listEntrypoint request failed: %s" (Printexc.to_string exn));
          Lwt.return `Null)

    method private rescan_projects ~(notify_back : Jsonrpc2.notify_back) () :
        unit Lwt.t =
      if !ongoing_project_scan then Lwt.return_unit
      else
        let* () = server_initialized in
        St.use_and_update_now server_state
        @@ fun sstate ->
        let* projects, sstate = self#scan_projects ~notify_back sstate in
        let sstate = { sstate with projects } in
        Lwt.return sstate

    method! on_unknown_request ~notify_back ~server_request:_ ~id meth params =
      self#on_request_unhandled ~notify_back ~id
        (Client_request.UnknownRequest { meth; params })

    method! on_request_unhandled : type r.
        notify_back:_ -> id:_ -> r Client_request.t -> r Lwt.t =
      (* Override to process other requests *)
      fun ~notify_back ~id r ->
        match r with
        | TextDocumentDeclaration (params : TextDocumentPositionParams.t) ->
          self#on_req_declaration ~notify_back ~uri:params.textDocument.uri
            ~pos:params.position ()
        | TextDocumentReferences (params : ReferenceParams.t) ->
          self#on_req_references ~notify_back ~uri:params.textDocument.uri
            ~pos:params.position ()
        | TextDocumentTypeDefinition (params : TypeDefinitionParams.t) ->
          self#on_req_type_definition ~notify_back ~uri:params.textDocument.uri
            ~pos:params.position ()
        | TextDocumentFormatting params ->
          self#on_req_document_formatting ~notify_back params
        | TextDocumentRename params ->
          self#on_req_document_rename ~notify_back params
        | WorkspaceSymbol _params -> Lwt.return_none
        | UnknownRequest { meth = "catala.listEntrypoints"; params } ->
          self#list_entrypoints
            (Option.map Linol_jsonrpc.Jsonrpc.Structured.yojson_of_t params)
        | UnknownRequest { meth = "catala.getTraceAssert"; params } ->
          self#get_trace_assert
            (Option.map Linol_jsonrpc.Jsonrpc.Structured.yojson_of_t params)
        | UnknownRequest { meth = "catala.exceptionsAt"; params } ->
          self#exceptions_at
            (Option.map Linol_jsonrpc.Jsonrpc.Structured.yojson_of_t params)
        | UnknownRequest { meth = "catala.rescanProjects"; params = _ } ->
          let* () = self#rescan_projects ~notify_back () in
          Lwt.return `Null
        | UnknownRequest { meth = "catala.dependencyGraph"; params } ->
          self#dependency_graph
            (Option.map Linol_jsonrpc.Jsonrpc.Structured.yojson_of_t params)
        | UnknownRequest { meth; _ } ->
          Format.kasprintf Lwt.fail_with "Unknown LSP request received: %s" meth
        | _ -> super#on_request_unhandled ~notify_back ~id r

    method on_notif_doc_did_close ~notify_back:_ _d =
      (* Do nothing, we update documents through other requests *)
      Lwt.return_unit

    method! on_req_completion ~notify_back:_ ~id:_ ~uri ~pos ~ctx:_
        ~workDoneToken:_ ~partialResultToken:_ doc_state =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? document, diagnostics =
        retrieve_existing_document_now doc_id server_state
      in
      let*? completions =
        Lwt.return
          (DQ.lookup_completions document ~doc_content:doc_state.content pos
             diagnostics)
      in
      Lwt.return_some (`List completions)

    method! on_req_definition ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_
        ~partialResultToken:_ _doc_state =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? doc, _diagnostics =
        retrieve_existing_document doc_id server_state
      in
      match DQ.lookup_def ~doc_id doc pos with
      | None -> Lwt.return_none
      | Some l ->
        let locs =
          List.map
            (fun (file, range) ->
              let uri = DocumentUri.of_path file in
              Location.create ~range ~uri)
            l
        in
        if locs = [] then Lwt.return_none else Lwt.return_some (`Location locs)

    method private on_req_declaration ~notify_back:_ ~(uri : Uri0.t)
        ~(pos : Position.t) () : Locations.t option t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? doc, _ = retrieve_existing_document doc_id server_state in
      match DQ.lookup_declaration ~doc_id doc pos with
      | None -> Lwt.return_none
      | Some l ->
        let locations =
          List.map
            (fun (file, range) ->
              let uri = DocumentUri.of_path file in
              Location.create ~range ~uri)
            l
        in
        let locs : Linol_lwt.Locations.t = `Location locations in
        Lwt.return_some locs

    method private on_req_references ~notify_back:_ ~(uri : Uri0.t)
        ~(pos : Position.t) () : Location.t list option Lwt.t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? doc, _ = retrieve_existing_document doc_id server_state in
      match DQ.lookup_usages ~doc_id doc pos with
      | None -> Lwt.return_none
      | Some l ->
        let locs =
          List.map
            (fun (file, range) ->
              let uri = DocumentUri.of_path file in
              Location.create ~range ~uri)
            l
        in
        if locs = [] then Lwt.return_none else Lwt.return_some locs

    method! on_req_hover ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_
        _doc_state : Hover.t option Lwt.t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? doc, _ = retrieve_existing_document doc_id server_state in
      let markdown =
        let ( let*? ) = Option.bind in
        let*? { hover; _ } = initialize_params.capabilities.textDocument in
        let*? { contentFormat; _ } = hover in
        Option.map (fun l -> List.mem MarkupKind.Markdown l) contentFormat
      in
      match DQ.get_hover_type ?markdown doc pos with
      | None -> Lwt.return_none
      | Some content -> Lwt.return_some content

    method private on_req_type_definition ~notify_back:_ ~(uri : Uri0.t)
        ~(pos : Position.t) () : Locations.t option Lwt.t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? doc, _ = retrieve_existing_document doc_id server_state in
      match DQ.lookup_type_declaration doc pos with
      | None -> Lwt.return_none
      | Some (file, range) ->
        let uri = DocumentUri.of_path file in
        let loc = Location.create ~range ~uri in
        Lwt.return_some (`Location [loc])

    method! on_req_symbol ~notify_back:_ ~id:_ ~uri ~workDoneToken:_
        ~partialResultToken:_ () :
        [ `DocumentSymbol of DocumentSymbol.t list
        | `SymbolInformation of SymbolInformation.t list ]
        option
        t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id do_none
      @@ fun () ->
      let*? doc, _ = retrieve_existing_document doc_id server_state in
      let all_symbols = DQ.lookup_document_symbols doc in
      Lwt.return_some (`SymbolInformation all_symbols)

    method! on_req_code_lens ~notify_back:_ ~id:_ ~uri ~workDoneToken:_
        ~partialResultToken:_ _doc_state : CodeLens.t list Lwt.t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri uri in
      check_ignore doc_id (fun () -> Lwt.return_nil)
      @@ fun () ->
      let* r =
        let*? doc, _ =
          retrieve_existing_document_when_ready doc_id server_state
        in
        Lwt.return (DQ.lookup_lenses doc)
      in
      match r with None -> Lwt.return_nil | Some l -> Lwt.return l

    method private on_req_document_formatting ~notify_back
        (params : DocumentFormattingParams.t) : TextEdit.t list option Lwt.t =
      let* () = server_initialized in
      let doc_id = Doc_id.of_lsp_uri params.textDocument.uri in
      check_ignore doc_id do_none
      @@ fun () ->
      protect_project_not_found_opt
      @@ fun () ->
      St.use server_state
      @@ fun _ ->
      Log.info (fun m -> m "trying to format document %a" Doc_id.format doc_id);
      match self#find_doc params.textDocument.uri with
      | None ->
        Log.warn (fun m ->
            m "cannot find document content of document %a" Doc_id.format doc_id);
        Lwt.return_none
      | Some { content = doc_content; _ } -> (
        let* r =
          Formatting.try_format_document ~notify_back ~doc_content doc_id
        in
        match r with
        | None ->
          Log.info (fun m -> m "failed to format document");
          Lwt.return_none
        | Some r ->
          Log.info (fun m -> m "document formatting done");
          Lwt.return_some r)

    method private on_req_document_rename ~notify_back:_
        {
          newName : string;
          position : Types.Position.t;
          textDocument : TextDocumentIdentifier.t;
          _;
        } : WorkspaceEdit.t Lwt.t =
      let* () = server_initialized in
      let empty_response = WorkspaceEdit.create () in
      let doc_id = Doc_id.of_lsp_uri textDocument.uri in
      check_ignore doc_id (fun () -> Lwt.return empty_response)
      @@ fun () ->
      let* r =
        protect_project_not_found_opt
        @@ fun () ->
        let*? doc, _ = retrieve_existing_document doc_id server_state in
        let*? all_occurences = Lwt.return (DQ.lookup_occurences doc position) in
        let changes : (Uri0.t * TextEdit.t list) list =
          let open Server_types in
          Doc_id.Map.map
            (fun rs ->
              Range.Set.elements rs
              |> List.map (fun range -> TextEdit.create ~newText:newName ~range))
            all_occurences
          |> Doc_id.Map.bindings
          |> List.map (fun (doc_id, ranges) -> Doc_id.to_lsp_uri doc_id, ranges)
        in
        Lwt.return_some (WorkspaceEdit.create ~changes ())
      in
      match r with None -> Lwt.return empty_response | Some r -> Lwt.return r
  end
