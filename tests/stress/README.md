# Stress programs

Run them from this directory with the released executable. `secs` holds the
number of seconds. Each program prints one result line; a missing line or an
exit code other than 0 is a failure.

```pwsh
cd tests\stress
Set-Content secs 600
$m = "..\..\build\miser.exe"
foreach ($f in "redefinition","instances","readtables","storm","packages") { & $m -- "$f.lsp"; "exit $LASTEXITCODE" }
$env:MISER_GC_THRESHOLD = 4000000   # once more with a small heap
```

| Program | What it does | Good result |
|---|---|---|
| `redefinition` | four threads call functions and methods while they are redefined | `R ... bad 0` |
| `instances` | the same, with `make-instance` and class changes | `R ... bad 0` |
| `readtables` | threads change copies of one readtable | `R ... bad 0` |
| `storm` | threads store new objects into old ones | `storm (...)`, no `BAD` |
| `packages` | lookups while packages change | `bad 0` |
| `slotrace` | threads read and write a slot while the class of the object changes | `slotrace: ... bad 0`; errors in the thread counts are fine |
| `memory-limit` | four threads fill the heap under a limit on the memory of the process; file `limit-mb` holds the megabytes to try for | `memory-limit: ... bad 0`, or an end with a message that memory ran out; never a crash |

`floats.lsp` needs no `secs`. It makes 6000 random functions with float loops
from a fixed seed, and compares each one interpreted and as native code:
`& $m -- floats.lsp` prints `floats: 6000 functions, 5986 native, bad 0` in
about 20 seconds. The number of native ones varies (5408 to 5986 so far). Use a Miser
built from `cl-stack` d88fa65 or later, which keeps floats in registers.

Known, and older than this branch: `No slot S1 in MK for SLOT-BOUNDP` (any
slot number) in `instances`. Count it and run again; anything else is new.

`shapes.lisp` calls functions in thousands of generated ways. The interpreter
and native code must write the same file:

```pwsh
& $m -e '(handler-bind ((warning (function muffle-warning))) (compile-file \"shapes.lisp\"))'
$env:SH_OUT = "i.txt"; $env:MISER_JIT = "0"; & $m -- go.lsp
$env:SH_OUT = "j.txt"; Remove-Item Env:MISER_JIT; & $m -- go.lsp
(Get-FileHash i.txt).Hash -eq (Get-FileHash j.txt).Hash; Get-Content j.txt -Tail 1   # True, and a line END
```
