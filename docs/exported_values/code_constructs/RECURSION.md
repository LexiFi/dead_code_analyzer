The reference files for this example are in the
[recursion](../../../examples/docs/exported_values/code_constructs/recursion) directory.

The reference takes place in `/tmp/docs/exported_values/code_constructs`, which
is a copy of the [code\_constructs](../../../examples/docs/exported_values/code_constructs)
directory. Reported locations may differ depending on the location of the source
files.

The compilation command is :
```
make -C recursion build
```

The analysis command is :
```
make -C recursion analyze
```

The compile + analyze command is :
```
make -C recursion
```

## First run

Code:
```OCaml
(* recursion_lib.ml *)

let rec unused_recursive n =
  if n <= 0 then 0 else unused_recursive (n - 1)

let rec factorial n =
  if n <= 1 then 1 else n * factorial (n - 1)
```
```OCaml
(* recursion_bin.ml *)

let () = assert (Recursion_lib.factorial 5 = 120)
```

There is no `recursion_lib.mli`, so all the toplevel values of `Recursion_lib`
are exported, and the compiler cannot report any of them. The analyzer keeps
track of the internal uses in that case (see
[`--internal`](../../USAGE.md#--internal)).

A recursive call is not a use. A value cannot be referenced from within its own
definition unless it is recursive, and removing the value removes its recursive
calls as well. Therefore, `Recursion_lib.factorial` is used only once, by
`Recursion_bin`, and `Recursion_lib.unused_recursive`, which is only referenced
by its own body, is unused.

Compile and analyze :
```
$ make -C recursion
make: Entering directory '/tmp/docs/exported_values/code_constructs/recursion'
ocamlopt -w +27+32 -bin-annot recursion_lib.ml recursion_bin.ml
dead_code_analyzer --nothing -E all .
Scanning files...
 [DONE]

.> UNUSED EXPORTED VALUES:
=========================
/tmp/docs/exported_values/code_constructs/recursion/recursion_lib.ml:3: unused_recursive

Nothing else to report in this section
--------------------------------------------------------------------------------


make: Leaving directory '/tmp/docs/exported_values/code_constructs/recursion'
```

As expected, the analyzer only reports `unused_recursive`.

## Limitation: mutual recursion

Only the references to a value from within its own definition are ignored.
In a group of mutually recursive values, such as

```OCaml
let rec is_even n = n = 0 || is_odd (n - 1)
and is_odd n = n <> 0 && is_even (n - 1)
```

`is_even` is used by `is_odd` and `is_odd` is used by `is_even`. Both uses are
still counted, so neither value is reported even if the group is never used
from the outside.
