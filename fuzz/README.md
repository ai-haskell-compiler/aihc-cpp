# Fuzzing aihc-cpp

Targets for [`aihc fuzz`](https://github.com/ai-haskell-compiler/aihc/blob/main/docs/aihc-manual/src/users/fuzz.md),
a coverage-guided fuzzer. This package is separate from `aihc-cpp`, so nothing
here is part of a release.

| Target | A run fails when |
| --- | --- |
| `fuzz-preprocess` | `preprocess` raises an exception, or uses too much time or memory |
| `fuzz-scale` | the time grows faster than the input: it repeats a part of a small input up to 32 KiB |
| `fuzz-condition` | `#if` selects a different branch from an independent evaluator of C expressions |
| `fuzz-lines` | the output lines do not stay in step with the input lines |

The checks are separate targets because the fuzzer does not mutate an input
that fails. A frequent failure would otherwise hide the code behind it.

`cpp.dict` holds the tokens for source files, and `condition.dict` those for
`#if` expressions.

## Running

`aihc fuzz` is not in aihc 1.0.2, so build aihc from git:

```bash
git clone https://github.com/ai-haskell-compiler/aihc ../aihc
(cd ../aihc && aihc build aihc --locked -O1 --executable aihc -o bin-git)
export AIHC_CORE_LIBS_ROOT=$(realpath ../aihc)
```

Then, from the root of this repository:

```bash
../aihc/bin-git/aihc fuzz exe:fuzz-preprocess -O1 --dictionary fuzz/cpp.dict --seeds test/Test/Fixtures/progress --timeout 250
../aihc/bin-git/aihc fuzz exe:fuzz-scale -O1 --dictionary fuzz/cpp.dict --seeds fuzz/seeds/scale --timeout 1000 --max-length 64
../aihc/bin-git/aihc fuzz exe:fuzz-condition -O1 --dictionary fuzz/condition.dict --seeds fuzz/seeds/condition --max-length 200
../aihc/bin-git/aihc fuzz exe:fuzz-lines -O1 --dictionary fuzz/cpp.dict --seeds test/Test/Fixtures/progress --max-length 1024
```

Failures go to `.aihc-fuzz/TARGET/failures`. Give such a file to the target on
its standard input to see the failure again. For `fuzz-scale`, the argument
`--print` writes the large source instead of preprocessing it.

GNU `cpp -traditional` is what GHC runs, so use it to decide whether a failure
is a bug in the library or in a target.
