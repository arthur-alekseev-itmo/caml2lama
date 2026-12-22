module LamaPP = struct
  open LamaAST.LamaAST
  open Format

  let separated sep pp = pp_print_list ~pp_sep:(fun fmt () -> pp_print_string fmt sep) pp
  let comma pp = separated ", " pp
  let string = pp_print_string
  let line fmt () = pp_print_cut fmt ()

  let pp_literal fmt = function
    | Integer value -> fprintf fmt "%Ld" value
    | Boolean value -> pp_print_bool fmt value
    | String value ->
        pp_print_char fmt '"';
        String.iter (fun c ->
          if c = '"' then pp_print_char fmt '"';
          pp_print_char fmt c) value;
        pp_print_char fmt '"'
    | Character c ->
        let text = match c with
          | '\'' -> "''"
          | '\n' -> "\\n"
          | '\t' -> "\\t"
          | c -> String.make 1 c
        in
        fprintf fmt "'%s'" text

  let pp_shape fmt shape =
    string fmt (match shape with
      | Box -> "box" | Val -> "val" | Str -> "str"
      | ArrayShape -> "array" | SexpShape -> "sexp" | Fun -> "fun")

  let tagged pp fmt (tag, args) =
    match args with
    | [] -> string fmt tag
    | _ -> fprintf fmt "%s(%a)" tag (comma pp) args

  let rec pp_pattern fmt = function
    | Wildcard -> pp_print_char fmt '_'
    | Bind name -> string fmt name
    | Alias (name, pattern) -> fprintf fmt "(%s @ %a)" name pp_pattern pattern
    | Constant literal -> pp_literal fmt literal
    | Cons (head, tail) -> fprintf fmt "(%a : %a)" pp_pattern head pp_pattern tail
    | SexpPattern (tag, args) -> tagged pp_pattern fmt (tag, args)
    | ArrayPattern items -> fprintf fmt "[%a]" (comma pp_pattern) items
    | ListPattern items -> fprintf fmt "{%a}" (comma pp_pattern) items
    | Shape shape -> fprintf fmt "#%a" pp_shape shape

  let public_prefix = function Local -> "" | Public -> "public "

  let infix_keyword = function
    | NonAssociative -> "infix" | LeftAssociative -> "infixl" | RightAssociative -> "infixr"

  let rec pp_expression fmt = function
    | Literal literal -> pp_literal fmt literal
    | Variable name -> string fmt name
    | InfixValue operator -> fprintf fmt "infix %s" operator
    | Lambda (parameters, body) ->
        fprintf fmt "@[<v>fun (%a) %a@]" (comma pp_pattern) parameters pp_body body
    | Skip -> string fmt "skip"
    | Scope scope -> fprintf fmt "@[<v>(%a@,)@]" pp_nested_scope scope
    | Sequence (first, rest) ->
        fprintf fmt "@[<v>%a;@,%a@]" pp_operand first pp_expression rest
    | Negate value -> fprintf fmt "- %a" pp_postfix_base value
    | Infix (operator, left, right) ->
        fprintf fmt "%a %s %a" pp_operand left operator pp_operand right
    | Call (callee, args) ->
        fprintf fmt "%a(%a)" pp_postfix_base callee (comma pp_expression) args
    | Index (base, index) -> fprintf fmt "%a[%a]" pp_postfix_base base pp_expression index
    | DotCall (base, name, args) ->
        fprintf fmt "%a.%s" pp_postfix_base base name;
        if args <> [] then fprintf fmt "(%a)" (comma pp_expression) args
    | Array items -> fprintf fmt "[%a]" (comma pp_expression) items
    | List items -> fprintf fmt "{%a}" (comma pp_expression) items
    | Sexp (tag, args) -> tagged pp_expression fmt (tag, args)
    | Let (pattern, value, body) ->
        fprintf fmt "@[<v>let %a = %a in@;<0 2>%a@]" pp_pattern pattern pp_expression value
          pp_expression body
    | If (condition, body, otherwise) ->
        fprintf fmt "@[<v>if %a then%a%a@,fi@]" pp_expression condition
          pp_nested_scope body (pp_print_option pp_else) otherwise
    | WhileDo (condition, body) ->
        fprintf fmt "@[<v>while %a do%a@,od@]" pp_expression condition pp_nested_scope body
    | DoWhile (body, condition) ->
        fprintf fmt "@[<v>do%a@,while %a od@]" pp_nested_scope body pp_expression condition
    | For { init; condition; step; body } ->
        fprintf fmt "@[<v>for%a,@;<0 2>%a,@;<0 2>%a@,do%a@,od@]" pp_nested_scope init
          pp_expression condition pp_expression step pp_nested_scope body
    | Case (value, first, rest) ->
        fprintf fmt "@[<v>case %a of@,%a%a@,esac@]" pp_expression value pp_branch first
          (fun fmt -> List.iter (fun branch -> fprintf fmt "@,| %a" pp_branch branch)) rest
    | Lazy value -> fprintf fmt "lazy %a" pp_operand value
    | Eta value -> fprintf fmt "eta %a" pp_operand value
    | Syntax alternatives -> fprintf fmt "syntax (%a)" pp_alternatives alternatives

  and pp_operand fmt = function
    | (Infix _ | Sequence _ | Let _ | Lazy _ | Eta _) as value -> pp_group fmt value
    | value -> pp_expression fmt value

  and pp_postfix_base fmt = function
    | (Negate _ | Literal (Integer _) | InfixValue _ | Sexp (_, [])) as value -> pp_group fmt value
    | value -> pp_operand fmt value

  and pp_group fmt value =
    fprintf fmt "(%a)" pp_expression value

  and pp_scope fmt { definitions; result } =
    fprintf fmt "@[<v>%a" (pp_print_list ~pp_sep:line pp_definition) definitions;
    (match result with
     | None -> ()
     | Some value ->
         if definitions <> [] then pp_print_cut fmt ();
         pp_expression fmt value);
    fprintf fmt "@]"

  and pp_nested_scope fmt scope =
    if scope.definitions <> [] || Option.is_some scope.result then
      fprintf fmt "@;<0 2>%a" pp_scope scope

  and pp_body fmt scope = fprintf fmt "{%a@,}" pp_nested_scope scope

  and pp_else fmt = function
    | Else body -> fprintf fmt "@,else%a" pp_nested_scope body
    | Elif (condition, body, otherwise) ->
        fprintf fmt "@,elif %a then%a%a" pp_expression condition pp_nested_scope body
          (pp_print_option pp_else) otherwise

  and pp_branch fmt (pattern, body) =
    fprintf fmt "@[<v>%a ->%a@]" pp_pattern pattern pp_nested_scope body

  and pp_definition fmt = function
    | Variables (visibility, first, rest) ->
        let kind = match visibility with Local -> "var" | Public -> "public" in
        fprintf fmt "%s %a%a;" kind pp_variable first
          (fun fmt -> List.iter (fun variable -> fprintf fmt ", %a" pp_variable variable)) rest
    | Function { visibility; name; parameters; body } ->
        fprintf fmt "@[<v>%sfun %s(%a) %a@]" (public_prefix visibility) name
          (comma pp_pattern) parameters pp_body body
    | InfixDefinition { visibility; operator; precedence; parameters = left, right; body } ->
        let keyword, relation, reference = match precedence with
          | At reference -> "infix", "at", reference
          | Before (reference, assoc) -> infix_keyword assoc, "before", reference
          | After (reference, assoc) -> infix_keyword assoc, "after", reference
        in
        fprintf fmt "@[<v>%s%s %s %s %s (%a, %a) %a@]" (public_prefix visibility)
          keyword operator relation reference pp_pattern left pp_pattern right pp_body body

  and pp_variable fmt (name, value) =
    string fmt name;
    Option.iter (fun value -> fprintf fmt " = %a" pp_operand value) value

  and pp_alternatives fmt (first, rest) =
    fprintf fmt "%a%a" pp_syntax_sequence first
      (fun fmt -> List.iter (fun branch -> fprintf fmt " | %a" pp_syntax_sequence branch)) rest

  and pp_syntax_sequence fmt { first; rest; action } =
    pp_syntax_binding fmt first;
    List.iter (fun binding -> fprintf fmt " %a" pp_syntax_binding binding) rest;
    Option.iter (fun action -> fprintf fmt " { %a }" pp_expression action) action

  and pp_syntax_binding fmt { discarded; pattern; parser; repetition } =
    if discarded then pp_print_char fmt '-';
    Option.iter (fun pattern -> fprintf fmt "%a=" pp_pattern pattern) pattern;
    pp_syntax_primary fmt parser;
    Option.iter (fun repetition -> pp_print_char fmt (match repetition with
      | ZeroOrMore -> '*' | OneOrMore -> '+' | Optional -> '?')) repetition

  and pp_syntax_primary fmt = function
    | ParserName (name, args) ->
        string fmt name;
        List.iter (fun args -> fprintf fmt "[%a]" (comma pp_expression) args) args
    | ParserGroup alternatives -> fprintf fmt "(%a)" pp_alternatives alternatives
    | ParserExpression value -> fprintf fmt "$(%a)" pp_expression value

  let pp_compilation_unit fmt { imports; body } =
    fprintf fmt "@[<v>";
    List.iter (fun name -> fprintf fmt "import %s;@," name) imports;
    fprintf fmt "%a@]" pp_scope body

  let to_string unit = asprintf "%a" pp_compilation_unit unit
end
