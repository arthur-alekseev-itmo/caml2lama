module Runner = struct
  module Config = RunnerConfig.RunnerConfig
  module Compiler = Compiler.Compiler
  module Names = Depend.String.Set
  module Units = Map.Make (String)

  type source = { implementation : string option; interface : string option }
  type parsed = {
    implementation : (string * Parsetree.structure) option;
    interface : (string * Parsetree.signature) option;
    dependencies : Names.t;
  }

  exception Error of string

  let fail fmt = Printf.ksprintf (fun message -> raise (Error message)) fmt

  let valid_unit name =
    let valid_first = function 'A' .. 'Z' -> true | _ -> false in
    let valid_char = function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
      | _ -> false
    in
    name <> "" && valid_first name.[0] && String.for_all valid_char name

  let sources input =
    Sys.readdir input |> Array.fold_left (fun units filename ->
      let ext = Filename.extension filename in
      if ext <> ".ml" && ext <> ".mli" then units else
        let name = String.capitalize_ascii (Filename.remove_extension filename) in
        if not (valid_unit name) then fail "%s: invalid compilation unit filename" filename;
        let source = match Units.find_opt name units with
          | Some source -> source
          | None -> { implementation = None; interface = None }
        in
        let path = Filename.concat input filename in
        let source = match ext, source with
          | ".ml", { implementation = None; _ } -> { source with implementation = Some path }
          | ".mli", { interface = None; _ } -> { source with interface = Some path }
          | _ -> fail "%s: duplicate input for compilation unit %s" path name
        in
        Units.add name source units) Units.empty

  let parse parser path =
    Location.input_name := path;
    In_channel.with_open_bin path (fun channel ->
      let lexbuf = Lexing.from_channel channel in
      Location.init lexbuf path;
      path, parser lexbuf)

  let parse_unit (source : source) =
    let implementation = Option.map (parse Parse.implementation) source.implementation in
    let interface = Option.map (parse Parse.interface) source.interface in
    Depend.free_structure_names := Names.empty;
    Option.iter (fun (_, ast) -> Depend.add_implementation Depend.String.Map.empty ast) implementation;
    Option.iter (fun (_, ast) -> Depend.add_signature Depend.String.Map.empty ast) interface;
    { implementation; interface; dependencies = !Depend.free_structure_names }

  let dependency_order units =
    let rec visit chain active (visited, order as state) name =
      if Names.mem name visited then state
      else if Names.mem name active then
        fail "cyclic OCaml dependencies: %s" (String.concat " -> " (List.rev (name :: chain)))
      else match Units.find_opt name units with
        | None -> state
        | Some unit ->
            let active = Names.add name active in
            let visited, order = Names.fold (fun dep state -> visit (name :: chain) active state dep)
              unit.dependencies state in
            Names.add name visited, (name, unit) :: order
    in
    let _, order = Units.fold (fun name _ state -> visit [] Names.empty state name)
      units (Names.empty, []) in
    List.rev order

  let typecheck env (name, unit) =
    let declared = Option.map (fun (path, ast) ->
      Location.input_name := path;
      (Typemod.type_interface env ast).sig_type) unit.interface in
    let signature = match unit.implementation with
      | None -> Option.get declared
      | Some (path, ast) ->
          Location.input_name := path;
          let _, signature, names, _, final_env = Typemod.type_structure env ast in
          let signature = Typemod.Signature_names.simplify final_env names signature in
          match declared with
          | None -> Typemod.check_nongen_signature final_env signature; signature
          | Some declared -> Includemod.check_implementation final_env signature declared; declared
    in
    let env = Env.add_module (Ident.create_local name) Types.Mp_present (Types.Mty_signature signature) env in
    let exports = List.filter_map (function
      | Types.Sig_value (id, _, Types.Exported) -> Some (Ident.name id)
      | _ -> None) signature in
    env, (name, unit.implementation, exports)

  let translate dependencies (name, implementation, exports) =
    Option.map (fun (path, ast) ->
      match Compiler.compile ~unit_:(name, exports) ~dependencies ast with
      | Ok lama ->
          let filename = Filename.remove_extension (Filename.basename path) ^ ".lama" in
          name, filename, lama
      | Error error -> raise (Error (Format.asprintf "%a" Compiler.pp_error error))) implementation

  let rec ensure_directory path =
    if Sys.file_exists path then (
      if not (Sys.is_directory path) then fail "%s: not a directory" path
    ) else (
      ensure_directory (Filename.dirname path);
      Unix.mkdir path 0o777
    )

  let ensure_alias target alias =
    match Unix.lstat alias with
    | { st_kind = Unix.S_LNK; _ } when Unix.readlink alias = target -> ()
    | _ -> fail "%s: cannot create Lama import alias; path already exists" alias
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Unix.symlink target alias

  let emit output translations =
    if output = "" then fail "output directory must not be empty";
    ensure_directory output;
    let imported = List.fold_left (fun names (_, _, (unit : LamaAST.LamaAST.compilation_unit)) ->
      List.fold_left (fun names name -> Names.add name names) names unit.imports) Names.empty translations in
    List.iter (fun (name, filename, _) ->
      let canonical = name ^ ".lama" in
      if canonical <> filename && Names.mem name imported then
        ensure_alias filename (Filename.concat output canonical)) translations;
    List.iter (fun (_, filename, lama) ->
      let path = Filename.concat output filename in
      Out_channel.with_open_text path (fun channel ->
        let fmt = Format.formatter_of_out_channel channel in
        Format.fprintf fmt "%a@." LamaPP.LamaPP.pp_compilation_unit lama)) translations

  let run (config : Config.t) =
    let input_name = !Location.input_name in
    let free_names = !Depend.free_structure_names in
    Fun.protect ~finally:(fun () ->
      Location.input_name := input_name;
      Depend.free_structure_names := free_names) (fun () ->
      try
        let units = Units.map parse_unit (sources config.input) in
        if Units.is_empty units then fail "%s: no OCaml source files" config.input;
        let order = dependency_order units in
        Compmisc.init_path ~dir:config.input ();
        let env = Compmisc.initial_env () in
        let _, checked = List.fold_left_map typecheck env order in
        let dependencies = List.filter_map (function
          | name, Some _, _ -> Some name | _, None, _ -> None) checked in
        let translations = List.filter_map (translate dependencies) checked in
        emit config.output translations;
        Ok ()
      with
      | Error message | Sys_error message -> Result.Error message
      | Unix.Unix_error (error, _, path) -> Result.Error (path ^ ": " ^ Unix.error_message error)
      | exn -> Result.Error (Format.asprintf "%a" Location.report_exception exn))
end
