# Fuzz

These scripts stress the compiler with generated programs and look for crashes, hangs, and wrong answers.

```
$ dune build
$ python3 test/fuzz/test_stress.py
ran 10 long and deeply nested programs
no failures
```

A script exits 0 when nothing failed and you can set `JOBS` to change how many processes it runs on or `RIPEC` to point at a different build.

## Scripts

| Script | Args | What it does |
| --- | --- | --- |
| `test_stress.py` | | Throws huge and deeply nested programs at it to make sure nothing blows up |
| `test_well_typed.py` | `<seed> <runs>` | Makes up `i32` arithmetic that type checks and checks the exit value |
| `test_determinism.py` | | Builds every program in `test/programs` twice for x86 and checks the objects match byte for byte |
| `test_reduce.py` | `--limit N` `<file.rp>` | Shrinks a failing program with [cvise](https://github.com/marxin/cvise) until it's the smallest one with the same tag and first error |
| `test_gen_goldens.py` | `<dir> ...` `--write` | Regenerates `compilererr.txt` goldens for programs in `test/programs` |
