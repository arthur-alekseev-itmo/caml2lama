open Cmdliner

module Main = struct
  module Config = Caml2lama.RunnerConfig.RunnerConfig
  module Runner = Caml2lama.Runner.Runner

  let run input output = Runner.run { Config.input; output }

  let directory index name doc =
    Arg.(required & pos index (some dirpath) None & info [] ~docv:name ~doc)

  let command =
    let input = directory 0 "INPUT" "Directory containing the OCaml sources." in
    let output = directory 1 "OUTPUT" "Directory to write the Lama sources into." in
    let info = Cmd.info "caml2lama" ~doc:"Typecheck and translate OCaml sources to Lama." in
    Cmd.v info Term.(const run $ input $ output)
end

let () = exit (Cmd.eval_result Main.command)
