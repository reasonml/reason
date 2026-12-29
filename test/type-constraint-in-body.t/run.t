  $ refmt ./input.ml | tee formatted.re
  let f = (x): int => x;
  let f = (x): Foo.bar => x;
  let f = (x, y): int => x + y;
  let f = (x): (int => int) => x;

  $ refmt ./formatted.re | tee formatted_back.re
  let f = (x): int => x;
  let f = (x): Foo.bar => x;
  let f = (x, y): int => x + y;
  let f = (x): (int => int) => x;

  $ diff formatted.re formatted_back.re

Check that formatting preserves callbacks whose bodies can also parse as types.
  $ refmt ./callbacks.re > callbacks_fmt.re
  $ refmt --parse re --print ml ./callbacks.re > before.ml
  $ refmt --parse re --print ml ./callbacks_fmt.re > after.ml
  $ diff before.ml after.ml
  $ ocamlc -c after.ml
  $ refmt ./callbacks_fmt.re | diff ./callbacks_fmt.re -
