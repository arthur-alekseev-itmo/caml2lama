module Compiler = struct
  open Parsetree
  module Lama = LamaAST.LamaAST

  type error = { location : Location.t; message : string }
  exception Unsupported of error

  let pp_error fmt { location; message } =
    Format.fprintf fmt "%a: %s" Location.print_loc location message

  let unsupported location form =
    raise (Unsupported { location; message = "Unsupported OCaml " ^ form })

  let scope result : Lama.scope = { definitions = []; result = Some result }
  let unit_value = Lama.Sexp ("Unit", [])

  let starts_with prefix name = String.starts_with ~prefix name
  let alnum = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false
  let keywords = [
    "after"; "array"; "at"; "before"; "box"; "case"; "do"; "elif"; "else";
    "esac"; "eta"; "false"; "fi"; "for"; "fun"; "if"; "import"; "infix";
    "infixl"; "infixr"; "lazy"; "let"; "in"; "od"; "of"; "public"; "sexp";
    "skip"; "str"; "syntax"; "then"; "true"; "val"; "var"; "while"
  ]

  let encode prefix name =
    let buffer = Buffer.create (String.length prefix + 2 * String.length name) in
    Buffer.add_string buffer prefix;
    String.iter (fun c -> Printf.bprintf buffer "%02x" (Char.code c)) name;
    Buffer.contents buffer

  let identifier name =
    match name.[0] with
    | 'a' .. 'z' when String.for_all alnum name && not (List.mem name keywords)
                      && not (starts_with "ocaml" name) -> name
    | _ -> encode "ocaml" name

  let tag name =
    if String.for_all alnum name && name <> "Unit" && name <> "Tuple"
       && not (starts_with "Ocaml" name) then name
    else encode "Ocaml" name

  let unqualified (id : Longident.t Location.loc) =
    match id.txt with
    | Lident name -> name
    | _ -> unsupported id.loc "qualified identifier"

  let infix = function
    | ("+" | "-" | "*" | "/" | "<" | "<=" | ">" | ">=") as op -> Some op
    | "mod" -> Some "%"
    | _ -> None

  let primitive name = Option.is_some (infix name) || List.mem name ["&&"; "||"; "~-"; "~+"; "="; "<>"; "=="; "!="]

  let binder (name : string Location.loc) =
    if primitive name.txt then unsupported name.loc "primitive operator binding";
    identifier name.txt

  let literal { pconst_desc; pconst_loc } : Lama.literal =
    match pconst_desc with
    | Pconst_integer (value, None) ->
        (match int_of_string_opt value with
         | Some n -> Integer (Int64.of_int n)
         | None -> unsupported pconst_loc "integer outside the machine-int range")
    | Pconst_char value -> Character value
    | Pconst_string (value, _, _) ->
        if String.contains value '\n' || String.contains value '\r' then
          unsupported pconst_loc "multiline string literal";
        String value
    | Pconst_integer (_, Some _) -> unsupported pconst_loc "suffixed integer literal"
    | Pconst_float _ -> unsupported pconst_loc "floating-point literal"

  let tuple_items location items =
    List.map (function
      | None, item -> item
      | Some _, _ -> unsupported location "labelled tuple") items

  let rec strip_pattern pat =
    match pat.ppat_desc with
    | Ppat_constraint (pat, _) -> strip_pattern pat
    | _ -> pat

  let rec pattern pat : Lama.pattern =
    let { ppat_desc; ppat_loc; _ } = strip_pattern pat in
    match ppat_desc with
    | Ppat_any -> Wildcard
    | Ppat_var name -> Bind (binder name)
    | Ppat_alias (pat, name) -> Alias (binder name, pattern pat)
    | Ppat_constant value -> Constant (literal value)
    | Ppat_tuple (items, Closed) -> SexpPattern ("Tuple", List.map pattern (tuple_items ppat_loc items))
    | Ppat_array items -> ArrayPattern (List.map pattern items)
    | Ppat_construct (id, arg) ->
        (match unqualified id, arg with
         | "()", None -> SexpPattern ("Unit", [])
         | "true", None -> Constant (Boolean true)
         | "false", None -> Constant (Boolean false)
         | "[]", None -> ListPattern []
         | "::", Some ([], { ppat_desc = Ppat_tuple ([None, head; None, tail], Closed); _ }) ->
             Cons (pattern head, pattern tail)
         | "::", _ -> unsupported ppat_loc "list constructor pattern"
         | name, None -> SexpPattern (tag name, [])
         | name, Some ([], arg) -> SexpPattern (tag name, [pattern arg])
         | _, Some (_ :: _, _) -> unsupported ppat_loc "existential constructor pattern")
    | _ -> unsupported ppat_loc "pattern"

  let rec strip_expression expr =
    match expr.pexp_desc with
    | Pexp_constraint (expr, _) | Pexp_coerce (expr, _, _) | Pexp_newtype (_, expr) ->
        strip_expression expr
    | _ -> expr

  let link_name unit_name value = encode "ocamlLink" unit_name ^ encode "x" value

  let compile ?unit_ ?(dependencies = []) ast =
    let imports = ref [] in
    let rec expression expr : Lama.expression =
      let { pexp_desc; pexp_loc; _ } = strip_expression expr in
      match pexp_desc with
      | Pexp_ident { txt = Lident name; loc } ->
          if primitive name then unsupported loc "first-class primitive operator";
          Variable (identifier name)
      | Pexp_ident { txt = Ldot ({ txt = Lident unit_name; _ }, { txt = name; _ }); _ }
        when List.mem unit_name dependencies ->
          if not (List.mem unit_name !imports) then imports := unit_name :: !imports;
          Variable (link_name unit_name name)
      | Pexp_ident id -> unsupported id.loc "qualified identifier outside the input units"
      | Pexp_constant value -> Literal (literal value)
      | Pexp_let (flag, bindings, body) ->
          bindings_in pexp_loc flag bindings (expression body)
      | Pexp_function (params, _, body) ->
          let first, body = function_parts pexp_loc params body in
          Lambda ([first], scope body)
      | Pexp_apply (callee, args) ->
          let args = List.map (function
            | Asttypes.Nolabel, arg -> arg
            | _, arg -> unsupported arg.pexp_loc "labelled or optional argument") args in
          application pexp_loc callee args
      | Pexp_match (value, branches) -> match_expression pexp_loc (expression value) branches
      | Pexp_tuple items -> Sexp ("Tuple", List.map expression (tuple_items pexp_loc items))
      | Pexp_construct (id, arg) ->
          (match unqualified id, arg with
           | "()", None -> unit_value
           | "true", None -> Literal (Boolean true)
           | "false", None -> Literal (Boolean false)
           | "[]", None -> List []
           | "::", Some { pexp_desc = Pexp_tuple [None, head; None, tail]; _ } ->
               Infix (":", expression head, expression tail)
           | "::", _ -> unsupported pexp_loc "list constructor expression"
           | name, arg -> Sexp (tag name, Option.to_list (Option.map expression arg)))
      | Pexp_array items -> Array (List.map expression items)
      | Pexp_ifthenelse (condition, yes, no) ->
          let no = Option.fold ~none:unit_value ~some:expression no in
          If (expression condition, scope (expression yes), Some (Else (scope no)))
      | Pexp_sequence (first, rest) -> Sequence (expression first, expression rest)
      | Pexp_while (condition, body) ->
          Sequence (WhileDo (expression condition, scope (expression body)), unit_value)
      | _ -> unsupported pexp_loc "expression"

    and application location callee args : Lama.expression =
      let name = match (strip_expression callee).pexp_desc with
        | Pexp_ident { txt = Lident name; _ } -> name
        | _ -> ""
      in
      match name, args with
      | "&&", [left; right] ->
          If (expression left, scope (expression right), Some (Else (scope (Literal (Boolean false)))))
      | "||", [left; right] ->
          If (expression left, scope (Literal (Boolean true)), Some (Else (scope (expression right))))
      | "~-", [value] -> Negate (expression value)
      | "~+", [value] -> expression value
      | _, [left; right] when Option.is_some (infix name) ->
          Infix (Option.get (infix name), expression left, expression right)
      | ("=" | "<>" | "==" | "!="), _ -> unsupported location "equality operator"
      | _ when primitive name -> unsupported location "unsaturated primitive operator application"
      | _ -> List.fold_left (fun callee arg -> Lama.Call (callee, [expression arg])) (expression callee) args

    and function_parts location params body =
      let params = List.filter_map (fun { pparam_desc; pparam_loc } ->
        match pparam_desc with
        | Pparam_newtype _ -> None
        | Pparam_val (Asttypes.Nolabel, None, pat) -> Some (pattern pat)
        | Pparam_val _ -> unsupported pparam_loc "labelled or optional parameter") params in
      let params, body = match body with
        | Pfunction_body body -> params, expression body
        | Pfunction_cases (cases, location, _) ->
            let arg = "ocamlArgument" in
            params @ [Lama.Bind arg], match_expression location (Lama.Variable arg) cases
      in
      match params with
      | [] -> unsupported location "function without a value parameter"
      | first :: rest ->
          first, List.fold_right (fun param body -> Lama.Lambda ([param], scope body)) rest body

    and match_expression location value cases : Lama.expression =
      let branch { pc_lhs; pc_guard; pc_rhs } =
        Option.iter (fun guard -> unsupported guard.pexp_loc "match guard") pc_guard;
        pattern pc_lhs, scope (expression pc_rhs)
      in
      match cases with
      | [] -> unsupported location "empty match"
      | first :: rest -> Case (value, branch first, List.map branch rest)

    and bindings_in location flag bindings body : Lama.expression =
      match flag, bindings with
      | Asttypes.Nonrecursive, [binding] ->
          Let (pattern binding.pvb_pat, expression binding.pvb_expr, body)
      | Nonrecursive, _ -> unsupported location "simultaneous nonrecursive bindings"
      | Recursive, bindings ->
          Scope { definitions = List.map recursive_function bindings; result = Some body }

    and recursive_function binding : Lama.definition =
      let pat = strip_pattern binding.pvb_pat in
      let expr = strip_expression binding.pvb_expr in
      match pat.ppat_desc, expr.pexp_desc with
      | Ppat_var name, Pexp_function (params, _, body) ->
          let first, body = function_parts expr.pexp_loc params body in
          Function { visibility = Local; name = binder name; parameters = [first]; body = scope body }
      | _ -> unsupported binding.pvb_loc "recursive binding other than a named function"

    in
    let definitions, finish = match unit_ with
      | Some (unit_name, first :: rest) ->
          let declaration name = link_name unit_name name, None in
          let publish name =
            Lama.Infix (":=", Variable (link_name unit_name name), Variable (identifier name))
          in
          let result = List.fold_right (fun name rest -> Lama.Sequence (publish name, rest))
            (first :: rest) Lama.Skip in
          [Lama.Variables (Public, declaration first, List.map declaration rest)], Some result
      | _ -> [], None
    in
    let rec structure = function
      | [] -> finish
      | { pstr_desc; pstr_loc } :: rest ->
          let continuation () = Option.value ~default:Lama.Skip (structure rest) in
          match pstr_desc with
          | Pstr_eval (expr, _) ->
              let value = expression expr in
              Some (match structure rest with None -> value | Some rest -> Lama.Sequence (value, rest))
          | Pstr_value (flag, bindings) -> Some (bindings_in pstr_loc flag bindings (continuation ()))
          | Pstr_type _ -> unsupported pstr_loc "type declaration"
          | Pstr_typext _ -> unsupported pstr_loc "type extension"
          | Pstr_exception _ -> unsupported pstr_loc "exception declaration"
          | Pstr_primitive _ -> unsupported pstr_loc "external declaration"
          | Pstr_module _ | Pstr_recmodule _ | Pstr_modtype _ -> unsupported pstr_loc "module declaration"
          | Pstr_open _ -> unsupported pstr_loc "open declaration"
          | Pstr_include _ -> unsupported pstr_loc "include declaration"
          | Pstr_class _ | Pstr_class_type _ -> unsupported pstr_loc "class declaration"
          | Pstr_attribute _ -> unsupported pstr_loc "standalone attribute"
          | Pstr_extension _ -> unsupported pstr_loc "structure extension"

    in
    try
      let result = structure ast in
      Ok ({ imports = List.sort String.compare !imports; body = { definitions; result } }
        : Lama.compilation_unit)
    with Unsupported error -> Error error
end
