module Runner : sig
  val run : RunnerConfig.RunnerConfig.t -> (unit, string) result
end
