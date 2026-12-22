module Compiler : sig
  type error = { location : Location.t; message : string }

  val pp_error : Format.formatter -> error -> unit
  val compile :
    ?unit_:string * string list ->
    ?dependencies:string list ->
    Parsetree.structure ->
    (LamaAST.LamaAST.compilation_unit, error) result
end
