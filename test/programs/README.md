# Programs

Each test is a directory with a `main.rp` and the output it should give you:

```
semantic/sizeof_array/
  main.rp          main = fn -> Int32 { return $sizeof(Array(Int16, 5)) };
  out.txt          exit: 10

recovery/alias_type_eats_next/
  main.rp          A = b: Int32;
  compilererr.txt  error: expected `;`
                     at main.rp:1:6
                       A = b: Int32;
                            ^ found :
```

Some tests also pass extra flags to `ripec` with a `flags.txt`. A `// BROKEN: <reason>` line at the top of `main.rp` means the test is known to fail.

```
$ python3 test/programs/run.py recovery
```
