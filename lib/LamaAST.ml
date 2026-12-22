module LamaAST = struct
  type identifier = string
  type unit_name = string
  type tag = string
  type operator = string

  type literal =
    | Integer of int64
    | String of string
    | Character of char
    | Boolean of bool

  type shape = Box | Val | Str | ArrayShape | SexpShape | Fun

  type pattern =
    | Wildcard
    | Bind of identifier
    | Alias of identifier * pattern
    | Constant of literal
    | Cons of pattern * pattern
    | SexpPattern of tag * pattern list
    | ArrayPattern of pattern list
    | ListPattern of pattern list
    | Shape of shape

  type visibility = Local | Public

  type associativity = NonAssociative | LeftAssociative | RightAssociative

  type precedence =
    | At of operator
    | Before of operator * associativity
    | After of operator * associativity

  type repetition = ZeroOrMore | OneOrMore | Optional

  type expression =
    | Literal of literal
    | Variable of identifier
    | InfixValue of operator
    | Lambda of pattern list * scope
    | Skip
    | Scope of scope
    | Sequence of expression * expression
    | Negate of expression
    | Infix of operator * expression * expression
    | Call of expression * expression list
    | Index of expression * expression
    | DotCall of expression * identifier * expression list
    | Array of expression list
    | List of expression list
    | Sexp of tag * expression list
    | Let of pattern * expression * expression
    | If of expression * scope * else_part option
    | WhileDo of expression * scope
    | DoWhile of scope * expression
    | For of {
        init : scope;
        condition : expression;
        step : expression;
        body : scope;
      }
    | Case of expression * case_branch * case_branch list
    | Lazy of expression
    | Eta of expression
    | Syntax of syntax_alternatives

  and else_part =
    | Else of scope
    | Elif of expression * scope * else_part option

  and case_branch = pattern * scope

  and scope = {
    definitions : definition list;
    result : expression option;
  }

  and definition =
    | Variables of visibility * variable_definition * variable_definition list
    | Function of {
        visibility : visibility;
        name : identifier;
        parameters : pattern list;
        body : scope;
      }
    | InfixDefinition of {
        visibility : visibility;
        operator : operator;
        precedence : precedence;
        parameters : pattern * pattern;
        body : scope;
      }

  and variable_definition = identifier * expression option

  and syntax_alternatives = syntax_sequence * syntax_sequence list

  and syntax_sequence = {
    first : syntax_binding;
    rest : syntax_binding list;
    action : expression option;
  }

  and syntax_binding = {
    discarded : bool;
    pattern : pattern option;
    parser : syntax_primary;
    repetition : repetition option;
  }

  and syntax_primary =
    | ParserName of identifier * expression list list
    | ParserGroup of syntax_alternatives
    | ParserExpression of expression

  type compilation_unit = {
    imports : unit_name list;
    body : scope;
  }
end
