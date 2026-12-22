  $ ../bin/main.exe fixtures/chain chain/out
  $ ls chain/out
  Middle.lama
  Zbase.lama
  app.lama
  middle.lama
  zbase.lama
  $ readlink chain/out/Zbase.lama
  zbase.lama
  $ readlink chain/out/Middle.lama
  middle.lama
  $ grep '^import ' chain/out/app.lama
  import Middle;
  import Zbase;
  $ grep '^public ' chain/out/zbase.lama
  public ocamlLink5a62617365x76616c7565;
  $ grep 'ocamlLink4d6964646c65x646f75626c65(ocamlLink5a62617365x76616c7565)' chain/out/app.lama > /dev/null
  $ ../bin/main.exe fixtures/chain chain/out
  $ (cd chain/out && cp app.lama App.lama && printf 'import App;\nwrite(ocamlLink417070x726573756c74)\n' > Check.lama && lamac -c -I . Zbase.lama && lamac -c -I . Middle.lama && lamac -c -I . App.lama && lamac -I . -o check Check.lama && ./check)
  40

  $ ../bin/main.exe fixtures/diamond diamond
  $ ls diamond
  Left.lama
  Right.lama
  Seed.lama
  Total.lama
  $ grep '^import ' diamond/Total.lama
  import Left;
  import Right;
  $ grep '^import Seed;' diamond/Left.lama diamond/Right.lama
  diamond/Left.lama:import Seed;
  diamond/Right.lama:import Seed;
  $ grep '^public ' diamond/Seed.lama
  public ocamlLink53656564x76616c7565;
  $ grep 'ocamlLink4c656674x76616c7565 + ocamlLink5269676874x76616c7565' diamond/Total.lama > /dev/null
  $ (cd diamond && printf 'import Total;\nwrite(ocamlLink546f74616cx76616c7565)\n' > Check.lama && lamac -c -I . Seed.lama && lamac -c -I . Left.lama && lamac -c -I . Right.lama && lamac -c -I . Total.lama && lamac -I . -o check Check.lama && ./check)
  9

  $ ../bin/main.exe fixtures/typeerror bad-type > type.log 2>&1 || echo rejected
  rejected
  $ grep -q 'fixtures/typeerror/Use.ml' type.log && grep -q 'string' type.log && test ! -e bad-type
  $ ../bin/main.exe fixtures/interfaceerror bad-interface > interface.log 2>&1 || echo rejected
  rejected
  $ grep -q 'string' interface.log && grep -q 'int' interface.log && test ! -e bad-interface
  $ ../bin/main.exe fixtures/unsupported bad-declaration > unsupported.log 2>&1 || echo rejected
  rejected
  $ grep -q 'fixtures/unsupported/Main.ml' unsupported.log && grep -q 'Unsupported OCaml module declaration' unsupported.log && test ! -e bad-declaration
  $ ../bin/main.exe fixtures/cycle bad-cycle > cycle.log 2>&1 || echo rejected
  rejected
  $ grep -q 'cyclic OCaml dependencies: A -> B -> A' cycle.log && test ! -e bad-cycle
  $ ../bin/main.exe fixtures/chain > args.log 2>&1 || echo rejected
  rejected
  $ grep -q 'OUTPUT' args.log
