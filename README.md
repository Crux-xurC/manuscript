# manuscript

Runs each calc row of an OCaml dune project in its own process, in a copy of the project instrumented with
[bisect_ppx](https://github.com/aantron/bisect_ppx), and records which coverage points the row passed and whether it gave the row's value
again.

It is one of the tools before [Chicomecoatl](https://github.com/Crux-xurC/chicomecoatl): its input is Chicomecoatl's table (Xipe Totec's
Book with columns added, crevice's `compiled_module` among them), and Chicomecoatl's `come seeding` reads its output.

## Use

```
nix develop
dune exec -- manuscript <project root> <table.jsonl> [--work DIR] [--timeout SECONDS]
```

1. The project is copied to a work directory (a temporary one, or `DIR`, which must not exist and is kept). **The project itself is never
   written to.** `_build`, `_opam` and `.git` are not copied
2. In the copy, every `library` stanza of every `dune` file gets `(instrumentation (backend bisect_ppx))` (comments in those files are
   dropped), and a directory `manuscript_harness/` is added with an executable that calls one row's function by the row's id:
   `check (Sample__Calc.clamp (0) (10) (5)) (5)` — the arguments and the expected value are the row's own source text. It is built with
   `dune build --instrument-with bisect_ppx`
3. Each row runs in its own process with its own `BISECT_FILE`, so its coverage is its own

One JSON object a line, for every call row of the table:

```json
{"call":"01M99NW2J8…","outcome":"same","coverage":[{"source":"lib/calc.ml","points":[{"offset":102,"count":1},{"offset":117,"count":0},…]}]}
```

| `outcome` | Meaning |
|---|---|
| `same` | the call gave a value equal (`=`) to the row's recorded value |
| `different` | it gave another value |
| `raised` | an exception escaped (`detail`: the message) |
| `signaled`, `exited`, `timeout` | the process was killed by a signal, exited otherwise, or ran out of time (`--timeout`, default 10 s) |
| `skipped` | not run (`detail` says why) |

`coverage` lists every point of every instrumented file, with how many times this row passed it (0: not passed); `offset` is characters
from the file's start, the unit crevice's `extent` uses.

**Which rows run**: a row whose function a person marked `pure` in Xipe Totec (and whose body has not changed since: `effect_source` not
`changed`), whose function's compiled module is known (crevice), and which was evaluated `ok` with an `exact` result. A `⟦id⟧` in an
argument becomes the referenced row's result when that row is exact. Everything else is `skipped`, with the reason.

**Needs**: dune 2.7 or later in the project (`instrumentation`); the libraries of the project only (an executable-only project has nothing
to instrument); bisect_ppx, ppxlib and the project's own dependencies in the environment.

## Tests

```
dune test
```

They cover the dune files' editing, the coverage files' reading and which rows run. Running a real project is checked with Chicomecoatl's
sample (`sample/make_manuscript.sh` there).
