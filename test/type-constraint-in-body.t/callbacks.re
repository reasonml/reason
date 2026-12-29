let apply = (x, f) => f(x);
let add = (x, y) => x + y;

let mapped = List.map((x: int) => (x: int), [1]);
let identity = apply(1, x => (x: int));
let sum = apply(1, x => (add(x, x): int));
let pair = apply(1, x => ((x, x): (int, int)));
let single = apply(1, x => ([x]: list(int)));
let constant = apply(1, x => ((y => x): int => int));

module type S = {let value: int;};
let read = m => apply(m, (module M: S) => (M.value: int));

let increment = apply(1, x => (x + 1: int));
let partial = apply(1, x => (add(1): int => int));
