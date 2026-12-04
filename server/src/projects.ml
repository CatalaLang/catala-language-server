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

open Catala_utils
open Server_types

let to_doc_id (i : Scan.item) = Doc_id.of_file i.file_name

module Scan_item = struct
  type t = Scan.item

  let compare { Scan.file_name; _ } { Scan.file_name = file_name'; _ } =
    Doc_id.(compare (of_file file_name) (of_file file_name'))

  let format fmt { Scan.file_name; _ } = Format.pp_print_string fmt file_name
end

module ScanItemFiles = Set.Make (Scan_item)
module ModuleMap = String.Map

type project_file = {
  file : Scan.item;
  including_files : ScanItemFiles.t;
  used_by : ScanItemFiles.t;
}

type project_kind =
  | Clerk of { clerk_root_dir : string; clerk_config : Clerk_config.t }
  | No_clerk

module Project_graph = struct
  type relation = Used_by | Including

  module G :
    Graph.Sig.P
      with type V.t = Doc_id.t
       and type E.t = Doc_id.t * relation * Doc_id.t
       and type E.label = relation =
    Graph.Persistent.Digraph.ConcreteBidirectionalLabeled
      (struct
        type t = Doc_id.t

        let hash (doc_id : Doc_id.t) = Hashtbl.hash (doc_id :> string)

        let compare (x : Doc_id.t) (y : Doc_id.t) =
          String.compare (x :> string) (y :> string)

        let equal (x : Doc_id.t) (y : Doc_id.t) =
          String.equal (x :> string) (y :> string)
      end)
      (struct
        type t = relation

        let compare = compare
        let default = Used_by
      end)

  type t = G.t

  let build_graph project_files =
    Doc_id.Map.fold
      (fun _ { file; including_files; used_by } g ->
        let d_file = to_doc_id file in
        let g = G.add_vertex g d_file in
        let g =
          ScanItemFiles.fold
            (fun file' g -> G.add_edge_e g (to_doc_id file', Including, d_file))
            including_files g
        in
        let g =
          ScanItemFiles.fold
            (fun file' g -> G.add_edge_e g (to_doc_id file', Used_by, d_file))
            used_by g
        in
        g)
      project_files G.empty

  let remove_vertex
      ~(item : Scan.item)
      ~(compute_using_modules : Doc_id.t -> ScanItemFiles.t)
      g : t * Doc_id.Set.t (* returns (new graph * affected docs) *) =
    let deleted_doc_id = to_doc_id item in
    assert (G.mem_vertex g deleted_doc_id);
    let pred_documents =
      List.filter_map
        (function v, Including, _ -> Some v | _ -> None)
        (G.pred_e g deleted_doc_id)
    in
    let using_documents =
      List.filter_map
        (function _, Used_by, v -> Some v | _ -> None)
        (G.succ_e g deleted_doc_id)
    in
    (* module using this module should also try to relink to possible modules *)
    let g = G.remove_vertex g deleted_doc_id in
    let g =
      List.fold_left
        (fun g d ->
          let modules = compute_using_modules d in
          ScanItemFiles.fold
            (fun item g -> G.add_edge_e g (to_doc_id item, Used_by, d))
            modules g)
        g using_documents
    in
    g, Doc_id.Set.of_list (pred_documents @ using_documents)

  let update_vertex
      ~(prev_item : Scan.item)
      ~(new_item : Scan.item)
      ~(compute_used_modules : unit -> ScanItemFiles.t)
      g =
    let prev_doc_id = to_doc_id prev_item in
    let doc_id = to_doc_id new_item in
    assert (G.mem_vertex g prev_doc_id);
    let pred_edges =
      List.map
        (fun (v, r, _) -> v, r, doc_id)
        (G.pred_e g (to_doc_id prev_item))
    in
    let succ_edges =
      let using_edges =
        ScanItemFiles.fold
          (fun item el -> (doc_id, Used_by, to_doc_id item) :: el)
          (compute_used_modules ()) []
      in
      List.fold_left
        (fun el included_file ->
          let included_file = Mark.remove included_file in
          assert (not (Filename.is_relative included_file));
          (doc_id, Including, Doc_id.of_file included_file) :: el)
        using_edges new_item.included_files
    in
    let g = G.remove_vertex g prev_doc_id in
    List.fold_left G.add_edge_e g (pred_edges @ succ_edges)

  let all_affected_files ~ignored_documents doc_id g =
    let rec loop (visited, affected_files) vertex =
      if Doc_id.Set.mem vertex visited then visited, affected_files
      else if not (G.mem_vertex g vertex) then visited, affected_files
      else
        let visited = Doc_id.Set.add vertex visited in
        let pred_edges = G.pred_e g vertex in
        let including_files =
          List.filter_map
            (function d, Including, _ -> Some d | _ -> None)
            pred_edges
        in
        let visited, affected_files =
          match including_files with
          | [] -> visited, Doc_id.Set.add vertex affected_files
          | l -> List.fold_left loop (visited, affected_files) l
        in
        let succ_edges = G.succ_e g vertex in
        let fwd_deps = List.map (fun (_, _, d) -> d) succ_edges in
        List.fold_left loop (visited, affected_files) fwd_deps
    in
    let _, affected_files =
      (* [doc_id] may be part of the processed files, let's remove it *)
      loop (Doc_id.Set.remove doc_id ignored_documents, Doc_id.Set.empty) doc_id
    in
    affected_files

  let is_an_included_file vertex g =
    let pred_edges = G.pred_e g vertex in
    List.exists (function _, Including, _ -> true | _ -> false) pred_edges

  let including_files vertex g =
    let rec loop v =
      let pred_edges = G.pred_e g v in
      let including_documents =
        List.filter_map
          (function r, Including, _ -> Some r | _ -> None)
          pred_edges
      in
      if including_documents = [] then [v]
      else List.concat_map loop including_documents
    in
    loop vertex

  let included_files vertex g =
    let succ_edges = G.succ_e g vertex in
    List.filter_map
      (function _, Including, inc -> Some inc | _ -> None)
      succ_edges
end

let[@ocaml.warning "-32"] print_project_graph project_graph =
  let module M = Graph.Graphviz.Dot (struct
    include Project_graph.G

    let edge_attributes (_, e, _) =
      [
        `Label
          (match e with
          | Project_graph.Used_by -> "used by"
          | Including -> "including");
        `Color 4711;
      ]

    let default_edge_attributes _ = []
    let get_subgraph _ = None
    let vertex_attributes _ = [`Shape `Box]

    let vertex_name (v : Doc_id.t) =
      File.(basename (v :> string) |> fun f -> f -.- "")

    let default_vertex_attributes _ = []
    let graph_attributes _ = []
  end) in
  let f = Filename.temp_file "graph" ".dot" in
  let oc = open_out f in
  M.output_graph oc project_graph;
  close_out oc;
  Log.debug (fun m -> m "Project graph generated in '%s'" f)

type project = {
  project_dir : string;
  project_kind : project_kind;
  project_files : project_file Doc_id.Map.t;
  project_include_dirs : File.Set.t;
  project_stdlib : Global.raw_file option;
  project_graph : Project_graph.t;
  known_modules : ScanItemFiles.t ModuleMap.t;
}

module Projects = Set.Make (struct
  type t = project

  let compare p1 p2 = String.compare p1.project_dir p2.project_dir
end)

let update_project project projects =
  Projects.add project (Projects.remove project projects)

type projects = Projects.t
type t = projects
type error_handler = Doc_id.t * Linol_lwt.Range.t * Diagnostic.t -> unit

let empty = Projects.empty

let format_file ppf { file; including_files; used_by } =
  let open Format in
  fprintf ppf "file: %s, %aused by: %a" file.file_name
    (fun fmt -> function
      | [] -> () | l -> fprintf fmt "%a, " (pp_print_list pp_print_string) l)
    (ScanItemFiles.elements including_files
    |> List.map (fun { Scan.file_name; _ } -> file_name))
    (pp_print_list pp_print_string)
    (ScanItemFiles.elements used_by
    |> List.map (fun { Scan.file_name; _ } -> file_name))

let format_kind ppf =
  let open Format in
  function
  | Clerk { clerk_root_dir; _ } ->
    fprintf ppf "kind: clerk found in %s" clerk_root_dir
  | No_clerk -> fprintf ppf "kind: no clerk found"

let format_project ppf (p : project) =
  let open Format in
  fprintf ppf "@[<v 2>project dir: %s, %a, files:@ %a@]" p.project_dir
    format_kind p.project_kind
    (pp_print_list format_file)
    (List.map snd (Doc_id.Map.bindings p.project_files))

let format_projects ppf (projects : Projects.t) =
  let open Format in
  fprintf ppf "@[<v>%a@]"
    (pp_print_list format_project)
    (Projects.elements projects)

let lookup_project (doc_id : Doc_id.t) projects =
  let file = (doc_id :> File.t) in
  (* Lookup file in longest prefix project dir *)
  assert (not (Filename.is_relative file));
  let file = Filename.dirname file in
  let prefix_found = ref false in
  let is_prefix x = String.starts_with ~prefix:x.project_dir file in
  let lookup x =
    let is_prefix = is_prefix x in
    if is_prefix && not !prefix_found then (
      prefix_found := true;
      true)
    else if (not is_prefix) && !prefix_found then false
    else String.compare file x.project_dir >= 0
  in
  match Projects.find_last_opt lookup projects with
  | None -> None
  | Some x when is_prefix x -> Some x
  | Some _ -> None

let clean_item ({ Scan.file_name; included_files; _ } as item) : Scan.item =
  {
    item with
    file_name = File.clean_path file_name;
    included_files = List.map (Mark.map File.clean_path) included_files;
  }

let find_module_candidate
    ~(on_error : error_handler)
    ~(includes : File.Set.t)
    (file : Scan_item.t)
    (known_modules : ScanItemFiles.t ModuleMap.t)
    (used_module : string Mark.pos) : Scan_item.t option =
  let file_dir = File.dirname file.file_name in
  let includes = File.Set.add file_dir includes in
  let used_module_name = Mark.remove used_module in
  let possible_modules =
    Option.value ~default:ScanItemFiles.empty
      (ModuleMap.find_opt used_module_name known_modules)
    |> ScanItemFiles.filter (fun m ->
        File.Set.mem (File.dirname m.Scan.file_name) includes)
    |> ScanItemFiles.elements
  in
  match possible_modules with
  | [] -> None
  | [modul] -> Some modul
  | l -> (
    match
      List.find_opt (fun m -> file_dir = File.dirname m.Scan.file_name) l
    with
    | Some x -> Some x
    | None ->
      (* Multiple candidates possible: warn about it *)
      let mod_def, mod_use_pos = used_module in
      let msg = Format.sprintf "Module %s defined multiple times" mod_def in
      let related =
        List.filter_map
          (fun modul ->
            Option.map
              (fun mod_def -> Mark.get mod_def, "Conflicting definition")
              modul.Scan.module_def)
          l
      in
      let diag = Diagnostic.error_p ~related mod_use_pos (`String msg) in
      on_error (to_doc_id file, Utils.range_of_pos mod_use_pos, diag);
      (* TODO: handle the multiple case list *)
      None)

let retrieve_project_files ~on_error ~project_dir include_dirs =
  Log.info (fun m -> m "building inclusion graph of directory %s" project_dir);
  let tree = Scan.tree ~includes:include_dirs project_dir in
  let known_items : (string, Scan.item) Hashtbl.t = Hashtbl.create 10 in
  let known_modules =
    Seq.fold_left
      (fun mod_map (_, _, items) ->
        List.fold_left
          (fun mod_map item ->
            let item = clean_item item in
            Hashtbl.add known_items item.file_name item;
            match item.module_def with
            | None -> mod_map
            | Some module_def ->
              let module_def = Mark.remove module_def in
              (* Module with the same name may be declared multiple times *)
              ModuleMap.update module_def
                (function
                  | None -> Some (ScanItemFiles.singleton item)
                  | Some s -> Some (ScanItemFiles.add item s))
                mod_map)
          mod_map items)
      ModuleMap.empty tree
  in
  let g =
    Hashtbl.fold
      (fun _n item g ->
        Doc_id.(Map.add (of_file item.Scan.file_name))
          {
            file = item;
            including_files = ScanItemFiles.empty;
            used_by = ScanItemFiles.empty;
          }
          g)
      known_items Doc_id.Map.empty
  in
  let project_files =
    Hashtbl.fold
      (fun n item g ->
        let included_items =
          List.filter_map
            (fun includ ->
              Hashtbl.find_opt known_items (Mark.remove includ)
              |> function
              | Some x -> Some x
              | None ->
                Log.warn (fun m ->
                    m "Did not find included file '%s' declared in '%s'"
                      (Mark.remove includ) n);
                None)
            item.Scan.included_files
        in
        (* Update including files *)
        let g =
          List.fold_left
            (fun g included_item ->
              Doc_id.(Map.update (of_file included_item.Scan.file_name))
                (function
                  | None ->
                    Some
                      {
                        file = included_item;
                        including_files = ScanItemFiles.singleton item;
                        used_by = ScanItemFiles.empty;
                      }
                  | Some pf ->
                    Some
                      {
                        pf with
                        including_files =
                          ScanItemFiles.add item pf.including_files;
                      })
                g)
            g included_items
        in
        (* Update used-by files *)
        List.fold_left
          (fun g (used_module : string Mark.pos) ->
            find_module_candidate ~on_error ~includes:include_dirs item
              known_modules used_module
            |> function
            | None -> (* No file using this module *) g
            | Some modul ->
              (* Found a good module candidate *)
              Doc_id.(Map.update (of_file item.file_name))
                (function
                  | None ->
                    Some
                      {
                        file = item;
                        including_files = ScanItemFiles.empty;
                        used_by = ScanItemFiles.singleton modul;
                      }
                  | Some pf ->
                    Some
                      { pf with used_by = ScanItemFiles.add modul pf.used_by })
                g)
          g item.used_modules)
      known_items g
  in
  project_files, known_modules

let retrieve_include_dirs clerk_config =
  let config =
    {
      Clerk_cli.file = clerk_config;
      fix_path = Fun.id;
      ninja_file = None;
      test_flags = [];
      include_objects = false;
    }
  in
  let include_dirs =
    Scan.include_dirs ~config
    |> List.map File.clean_path
    |> List.map Global.raw_file
  in
  Log.debug (fun m ->
      m "Project included directories: %a" Utils.pp_string_list
        (include_dirs :> string list));
  File.Set.of_list (include_dirs :> string list)

let retrieve_project_stdlib project_dir clerk_config =
  let build_stdlib_path =
    File.(
      project_dir / clerk_config.Clerk_config.global.build_dir / "libcatala")
  in
  Some (Global.raw_file build_stdlib_path)

let process_config ~on_error (clerk_config, clerk_root_dir) =
  Log.debug (fun m -> m "clerk file found in '%s' directory" clerk_root_dir);
  let project_kind = Clerk { clerk_root_dir; clerk_config } in
  let project_dir = clerk_root_dir in
  let project_include_dirs = retrieve_include_dirs clerk_config in
  let project_files, known_modules =
    retrieve_project_files ~on_error ~project_dir project_include_dirs
  in
  let project_graph = Project_graph.build_graph project_files in
  let project_stdlib = retrieve_project_stdlib project_dir clerk_config in
  {
    project_dir;
    project_kind;
    project_files;
    project_graph;
    project_stdlib;
    project_include_dirs;
    known_modules;
  }

let default_config_from_dir ~on_error dir =
  Log.warn (fun m ->
      m "no clerk config file found, assuming default configuration");
  let project_dir = dir in
  let clerk_config = Clerk_config.default_config in
  let project_include_dirs = retrieve_include_dirs clerk_config in
  let project_files, known_modules =
    retrieve_project_files ~on_error ~project_dir project_include_dirs
  in
  let project_kind = No_clerk in
  let project_graph = Project_graph.build_graph project_files in
  let project_stdlib = retrieve_project_stdlib project_dir clerk_config in
  {
    project_dir;
    project_kind;
    project_files;
    project_graph;
    project_stdlib;
    project_include_dirs;
    known_modules;
  }

let project_of_dir ~on_error dir =
  match Utils.lookup_clerk_toml_in_parents dir with
  | Some conf -> process_config ~on_error conf
  | None -> default_config_from_dir ~on_error dir

let projects_of_dir ~on_error dir =
  match Utils.lookup_clerk_tomls_in_sub_directories ~on_error dir with
  | None -> [project_of_dir ~on_error dir]
  | Some configs -> List.map (process_config ~on_error) configs

let projects_of_workspace_folder ~on_error workspace_folder =
  (* Normalize path *)
  let project_dir =
    Uri.pct_decode
      (Linol_lwt.DocumentUri.to_path
         workspace_folder.Linol_lwt.WorkspaceFolder.uri)
  in
  (* TODO? Should we allow sub-clerk projects? I.e., should a clerk.toml in a
     sub-directory have priority over a parent clerk.toml and disjointing its
     project files from it? *)
  projects_of_dir ~on_error project_dir

let init ~on_error (params : Linol_lwt.InitializeParams.t) : projects =
  let ( let*? ) (x, err_msg) f =
    match x with
    | None ->
      err_msg ();
      Projects.empty
    | Some x -> f x
  in
  Log.debug (fun m -> m "initializing project");
  let no_workspace_folder_provided () =
    Log.warn (fun m -> m "no workspace folder provided")
  in
  let*? workspace_folders =
    params.workspaceFolders, no_workspace_folder_provided
  in
  let workspace_folders =
    match workspace_folders with None | Some [] -> None | x -> x
  in
  let*? workspace_folders = workspace_folders, no_workspace_folder_provided in
  List.fold_left
    (fun projects workspace_folder ->
      let new_projects =
        projects_of_workspace_folder ~on_error workspace_folder
      in
      List.fold_left
        (fun projects project ->
          Log.app (fun m -> m "project %s loaded" project.project_dir);
          Log.debug (fun m -> m "@[<v 2>project:@ %a@]" format_project project);
          Projects.add project projects)
        projects new_projects)
    Projects.empty workspace_folders

let find_file_in_project doc_id (project : project) =
  Doc_id.Map.find_opt doc_id project.project_files

let reload_project ~on_error project projects =
  let project = project_of_dir ~on_error project.project_dir in
  project, update_project project projects

exception Project_not_found

let find_or_populate_project ~on_error (doc_id : Doc_id.t) projects =
  let scan_dir () =
    let new_project =
      project_of_dir ~on_error (Filename.dirname (doc_id :> File.t))
    in
    match find_file_in_project doc_id new_project with
    | None ->
      Log.err (fun m ->
          m "did not find project for file %a after scanning" Doc_id.format
            doc_id);
      raise Project_not_found
    | Some file ->
      file, new_project, `Changed (update_project new_project projects)
  in
  match lookup_project doc_id projects with
  | Some project -> (
    let file_opt = find_file_in_project doc_id project in
    match file_opt with
    | None ->
      (* File is not found, let's rescan the whole project.. *)
      scan_dir ()
    | Some file -> file, project, `Unchanged)
  | None -> scan_dir ()

let update_known_modules ~prev_item ~new_item known_modules =
  let known_modules =
    match prev_item.Scan.module_def with
    | None -> known_modules
    | Some mod_def ->
      ModuleMap.update (Mark.remove mod_def)
        (function
          | None -> None
          | Some s ->
            let s = ScanItemFiles.remove prev_item s in
            if ScanItemFiles.is_empty s then None else Some s)
        known_modules
  in
  let known_modules =
    match new_item.Scan.module_def with
    | None -> known_modules
    | Some mod_def ->
      let mod_def = Mark.remove mod_def in
      ModuleMap.update mod_def
        (function
          | None -> Some (ScanItemFiles.singleton new_item)
          | Some s -> Some (ScanItemFiles.add new_item s))
        known_modules
  in
  known_modules

let eq_item (i : Scan.item) (i' : Scan.item) =
  let open Scan in
  let {
    file_name = fn;
    module_def = md;
    extrnal = ex;
    used_modules = um;
    included_files = inc;
    has_inline_tests = _;
    has_scope_tests = _;
    is_stdlib = _;
  } =
    i
  in
  let {
    file_name = fn';
    module_def = md';
    extrnal = ex';
    used_modules = um';
    included_files = inc';
    has_inline_tests = _;
    has_scope_tests = _;
    is_stdlib = _;
  } =
    i'
  in
  File.equal fn fn'
  && (Option.equal (Mark.equal String.equal)) md md'
  && ex = ex'
  && List.equal (Mark.equal String.equal) um um'
  && List.equal (Mark.equal File.equal) inc inc'

type update_result = {
  projects : projects;
  project : project;
  possibly_affected_files : Doc_id.Set.t;
}

let update_project_file
    ?project
    ~on_error
    ~(ignored_documents : Doc_id.Set.t)
    (doc_id : Doc_id.t)
    projects =
  let project, projects =
    match project with
    | None -> (
      let _project_file, project, r =
        find_or_populate_project ~on_error doc_id projects
      in
      match r with
      | `Unchanged -> project, projects
      | `Changed projects ->
        Log.debug (fun m ->
            m "Did not find file %a in projects" Doc_id.format doc_id);
        project, projects)
    | Some p ->
      Log.debug (fun m ->
          m "Found file %a in project %s" Doc_id.format doc_id p.project_dir);
      p, projects
  in
  match find_file_in_project doc_id project with
  | None ->
    Log.debug (fun m -> m "Did not find file %a " Doc_id.format doc_id);
    (* File did not previously exist: let's rescan everything *)
    let project, projects = reload_project ~on_error project projects in
    let possibly_affected_files =
      Project_graph.all_affected_files ~ignored_documents doc_id
        project.project_graph
    in
    { projects; project; possibly_affected_files }
  | Some project_file ->
    (* We found the file in a project, let's check if we need to reload the
       project or not *)
    let prev_item = project_file.file in
    let new_item =
      Scan.catala_file
        (doc_id :> string)
        (Option.get (Scan.get_lang (doc_id :> string)))
    in
    if eq_item prev_item new_item then
      let possibly_affected_files =
        Project_graph.all_affected_files ~ignored_documents doc_id
          project.project_graph
      in
      { projects; project; possibly_affected_files }
    else
      let () =
        Log.debug (fun m ->
            m
              "Found existing file %a in project %s with different \
               dependencies: updating project"
              Doc_id.format doc_id project.project_dir)
      in
      let known_modules =
        update_known_modules ~prev_item ~new_item project.known_modules
      in
      let project_graph =
        Project_graph.update_vertex ~prev_item ~new_item
          ~compute_used_modules:(fun () ->
            List.filter_map
              (fun mod_use ->
                find_module_candidate ~on_error
                  ~includes:project.project_include_dirs new_item known_modules
                  mod_use)
              new_item.used_modules
            |> ScanItemFiles.of_list)
          project.project_graph
      in
      let project = { project with known_modules; project_graph } in
      let possibly_affected_files =
        Project_graph.all_affected_files ~ignored_documents doc_id
          project.project_graph
      in
      Log.debug (fun m ->
          let open Format in
          m "Possibly affected files: %a"
            (pp_print_list
               ~pp_sep:(fun fmt () -> fprintf fmt ",@ ")
               Doc_id.format)
            (Doc_id.Set.elements possibly_affected_files));
      let projects = update_project project projects in
      { projects; project; possibly_affected_files }

let is_an_included_file doc_id project =
  Project_graph.is_an_included_file doc_id project.project_graph

let including_files doc_id project =
  Project_graph.including_files doc_id project.project_graph

let included_files doc_id project =
  Project_graph.included_files doc_id project.project_graph

let remove_project_file ~on_error doc_id project projects =
  Log.debug (fun m ->
      m "Deleting document %a from project" Doc_id.format doc_id);
  match find_file_in_project doc_id project with
  | None ->
    Log.debug (fun m ->
        m "Did not find project for removed file %a, doing nothing"
          Doc_id.format doc_id);
    (* File did not previously exist: let's rescan everything *)
    { projects; project; possibly_affected_files = Doc_id.Set.empty }
  | Some project_file ->
    (* Let's gather the dependencies and retrieve the affected files *)
    let item = project_file.file in
    let known_modules =
      (* Start by removing the known modules *)
      match item.Scan.module_def with
      | None -> project.known_modules
      | Some mod_def ->
        ModuleMap.update (Mark.remove mod_def)
          (function
            | None -> None
            | Some s ->
              let s = ScanItemFiles.remove item s in
              if ScanItemFiles.is_empty s then None else Some s)
          project.known_modules
    in
    let project_files =
      (* We also remove existing [used_by] relations *)
      let used_by_files =
        let open Project_graph in
        List.filter_map
          (function
            | l, Used_by, _ -> find_file_in_project l project | _ -> None)
          (G.pred_e project.project_graph doc_id)
      in
      List.fold_left
        (fun project_files (f : project_file) ->
          Doc_id.Map.update (to_doc_id f.file)
            (fun _ ->
              Some { f with used_by = ScanItemFiles.remove item f.used_by })
            project_files)
        project.project_files used_by_files
    in
    let compute_using_modules doc_id =
      match Doc_id.Map.find_opt doc_id project.project_files with
      | None -> ScanItemFiles.empty
      | Some { file; _ } ->
        List.filter_map
          (fun mod_use ->
            Log.debug (fun m ->
                m "lookup module candidate for %a" Doc_id.format doc_id);
            find_module_candidate ~on_error
              ~includes:project.project_include_dirs file known_modules mod_use)
          file.used_modules
        |> ScanItemFiles.of_list
    in
    let project_files =
      (* Don't forget to remove the file from the project *)
      Doc_id.Map.remove doc_id project_files
    in
    let project_graph, possibly_affected_files =
      Project_graph.remove_vertex ~item ~compute_using_modules
        project.project_graph
    in
    let project =
      { project with project_files; known_modules; project_graph }
    in
    Log.debug (fun m ->
        let open Format in
        m "Possibly affected files: %a"
          (pp_print_list ~pp_sep:pp_print_space Doc_id.format)
          (Doc_id.Set.elements possibly_affected_files));
    let projects = update_project project projects in
    { projects; project; possibly_affected_files }

type test_kind =
  | GUI of {
      tested_scope : Shared_ast.ScopeName.t;
      testing_scope : Shared_ast.ScopeName.t;
      title : string option;
      description : string option;
    }
  | Scope of Shared_ast.ScopeName.t

type input_var = string * Shared_ast.typ * bool (* true if optional *)
type output_var = string * Shared_ast.typ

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

type Catala_utils.Pos.attr += TestUI
type Catala_utils.Pos.attr += TestDescription of string
type Catala_utils.Pos.attr += TestTitle of string

(* A scope's inputs (name, type, is a context variable) and outputs. *)
let io_vars scope_sig =
  let open Shared_ast in
  ScopeVar.Map.fold
    (fun scope_var { Scopelang.Ast.svar_in_ty; svar_out_ty; svar_io; _ }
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
        if is_input then (var_name, svar_in_ty, is_context) :: input_vars
        else input_vars
      in
      input_vars, output_vars)
    scope_sig ([], [])

let list_file_entrypoints doc_id prg module_scopes : entrypoint list =
  let open Shared_ast in
  let open Scopelang.Ast in
  let path = doc_id in
  ScopeName.Map.fold
    (fun scopename sdecl acc ->
      let pos = Mark.get sdecl in
      let { scope_decl_name = _; scope_sig; _ } = Mark.remove sdecl in
      if Pos.has_attr pos TestUI then (
        let testing_scope = ScopeName.Map.find scopename module_scopes in
        match
          ScopeVar.Map.bindings testing_scope.Desugared.Ast.scope_sub_scopes
        with
        | [(_, tested_scope)] ->
          let title =
            Pos.get_attr pos (function
              | TestTitle s -> if s = "" then None else Some s
              | _ -> None)
          in
          let description =
            Pos.get_attr pos (function
              | TestDescription s -> if s = "" then None else Some s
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
        let input_vars, output_vars = io_vars scope_sig in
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

let fits_editor
    (editor : Catala_types_t.editor)
    (prg : Shared_ast.typed Scopelang.Ast.program)
    (input_vars, output_vars) =
  let open Shared_ast in
  let decl_ctx = prg.program_ctx in
  (* Scopelang wraps a context variable's input type in a default
     ([Scope.input_type]); the user enters the declared type. *)
  let declared ~is_context ty =
    match is_context, Mark.remove ty with
    | true, TDefault t -> t
    | true, TArrow (args, (TDefault ret, rpos)) ->
      Mark.copy ty (TArrow (args, Mark.add rpos (Mark.remove ret)))
    | _ -> ty
  in
  let scope_inputs scope =
    let decls =
      ModuleName.Map.fold
        (fun _ -> ScopeName.Map.union (fun _ d _ -> Some d))
        prg.program_modules prg.program_scopes
    in
    Option.map
      (fun d ->
        ScopeVar.Map.fold
          (fun _ (v : Scopelang.Ast.scope_var_ty) acc ->
            match Mark.remove v.svar_io.Desugared.Ast.io_input with
            | Catala_runtime.NoInput -> acc
            | OnlyInput -> v.svar_in_ty :: acc
            | Reentrant -> declared ~is_context:true v.svar_in_ty :: acc)
          (Mark.remove d).Scopelang.Ast.scope_sig [])
      (ScopeName.Map.find_opt scope decls)
  in
  let editor : Testui_types.editor =
    match editor with `TestEditor -> Test_editor | `RunWith -> Run_with
  in
  List.for_all
    (fun (_, ty, is_context) ->
      Testui_types.why_cannot_enter editor decl_ctx ~scope_inputs
        (declared ~is_context ty)
      = None)
    input_vars
  && List.for_all
       (fun (_, ty) -> Testui_types.why_cannot_expect decl_ctx ty = None)
       output_vars

let editor_accepts editor prg (e : entrypoint) =
  match e with
  | { kind = Test _; _ } -> false
  | { kind = NoInputScope { output_vars; _ }; _ } ->
    fits_editor editor prg ([], output_vars)
  | { kind = InputScope { input_vars; output_vars; _ }; _ } ->
    fits_editor editor prg (input_vars, output_vars)

let editor_can_fill editor prg scope_sig =
  fits_editor editor prg (io_vars scope_sig)

let list_entrypoints
    ~(get_prog :
       Doc_id.t ->
       (Shared_ast.typed Scopelang.Ast.program
       * Desugared.Ast.scope Shared_ast.ScopeName.Map.t)
       option
       Lwt.t)
    (project : project)
    (params : Catala_types_t.entrypoints_params) :
    Catala_types_t.entrypoints Lwt.t =
  let open Lwt.Syntax in
  let { Catala_types_t.only; path; no_variables; _ } = params in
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
      | Some (p, module_scope) -> Lwt.return [doc_id, p, module_scope]
    else
      let filtered_files =
        List.filter_map
          (fun ((doc_id : Doc_id.t), (project_file : project_file)) ->
            if
              String.starts_with ~prefix:path (doc_id :> string)
              && ScanItemFiles.is_empty project_file.including_files
            then (* is in tree & is not an included file *) Some doc_id
            else None)
          (Doc_id.Map.bindings project.project_files)
      in
      Lwt_list.filter_map_s
        (fun doc_id ->
          let* prg = get_prog doc_id in
          Lwt.return
            (Option.bind prg (fun (prg, module_scope) ->
                 Some (doc_id, prg, module_scope))))
        filtered_files
  in
  let entrypoints =
    List.concat_map
      (fun (doc_id, prg, module_scope) ->
        List.map (fun x -> prg.Scopelang.Ast.program_ctx, x)
        @@
        let entrypoints =
          list_file_entrypoints doc_id prg module_scope
          |> List.filter filter_entrypoint
        in
        match params.for_editor with
        | Some editor -> List.filter (editor_accepts editor prg) entrypoints
        | None -> entrypoints)
      files_and_prog
  in
  Lwt.return (List.map (entrypoint_to_json ~no_variables) entrypoints)
