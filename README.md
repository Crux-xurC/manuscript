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

## The C ABI side (`--llvm`)

```
dune exec -- manuscript --llvm <record.jsonl> [--source-root DIR] [--work DIR]
```

For C, nothing is run again. Xipe Totec's C adapter builds the project into one shared library with LLVM's source coverage
(`-fprofile-instr-generate -fcoverage-mapping`), and its seam (embody's `embody.c.fsx`) loads the library afresh for each row and writes
that row's counters to `rows/<call id>.profraw` while the row is evaluated. ecdysis, evaluating the rows a crash left, starts the REPL from
the same directory, so its rows are written there too. An evaluation run with `xipe eval --record` keeps the directory and its record names
it (the `pass` line's `kept`): that record is the input. For each row the record planned, `llvm-profdata merge` and `llvm-cov export` over
the library give its code regions in the project's files (embody's hooks and headers outside the project are left out):

```json
{"call":"01M9AB25Z4…","outcome":"recorded","coverage":[{"source":"src/calc.c","regions":[{"function":"add","start":[7,35],"end":[7,60],"offset":136,"end_offset":161,"count":1},…]}]}
```

| `outcome` | Meaning |
|---|---|
| `recorded` | the row's counters, written when its call finished (a row whose UBSan report made it an error included) |
| `no_coverage` | no counters (`detail` says why): the call did not finish — it ended the REPL (a segfault, ASan) and ecdysis did not finish it either, or it was never run |

A region is LLVM's code region: `start` and `end` are line and column (from 1, the end exclusive), `offset` and `end_offset` the same in
bytes from the file's start. `function` is the function the region belongs to (a `static` one without LLVM's `<file>:` prefix); a region
inside a macro is where the macro is written, so it may lie outside its function's text. The value is not checked here: the row's value is
the one Xipe Totec (or ecdysis) recorded from the same run.

A count too large for OCaml's int (llvm-cov's counts computed from other counters break on code LLVM's code extractor split, to INT64_MAX
and the like) is written as `4611686018427387903` (OCaml's `max_int`): take it as broken.

`--source-root DIR` reads the regions of the files under `DIR` instead of the record's project: a project of functions derivative lowered
names the original project's files (its IR was compiled from them), so it is read with the original project as its source root.

**Needs**: `llvm-profdata` and `llvm-cov` of the LLVM that built the library (the flake's, the same pin as Xipe Totec's), and the record's
kept directory (not yet taken away with `record/discard`).

## Tests

```
dune test
```

They cover the dune files' editing, the coverage files' reading, which rows run, and reading LLVM's export. Running a real project is checked with Chicomecoatl's
sample (`sample/make_manuscript.sh` there).
