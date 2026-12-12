# corecord-ir

Author: Carter Schonwald

From the package root (the repository root or an unpacked `cabal sdist`):

```sh
cabal test all --offline -w ghc-9.14.2 --test-show-details=direct
cabal repl lib:corecord-ir --offline -w ghc-9.14.2
```

GHC 9.14.2 supplies the dependencies. The sources use `OrPatterns`, so GHC
9.10 is too old. The separate `models/append` project, C frontend and kernel
sources are not needed for this library.

## Why is a checked jump still open?

In the REPL, give a function a datum `x` and a continuation `k` that accepts
one datum. Its whole body is a return: jump to `k` with `x`.

```haskell
import qualified LocalANF as A
import qualified LocalCPS as C
import qualified CPSIndex as I
let d = C.DataType (A.Bits 32); x = A.V 0; k = A.V 1
let body args = C.Block [] (C.Jump (A.SiteNo 0) (C.Var k) args)
let f args = C.Function (A.External "identity") [C.Bind x d, C.Bind k (C.Entry [d])] (body args)
fmap snd (I.indexJumps [f [C.Var x]])
fmap snd (I.indexJumps [f []])
```

The first call returns `Right` with one `OpenJump`: the checker knows `k`'s
argument shape, not which particular field it will denote. The second gives
`Left`: a known arity mismatch even though the target is unresolved.

## Follow the examples

The three Cabal suites are small programs under `scripts/maintenance/`:

- `test_local_anf.hs`: callers pass whole argument packets to named fields
  sharing a closure. `LocalANFIndex.indexCallers` reconstructs the reverse
  edges. The actuals belong to the caller's scope.
- `check_jump_construction.hs`: hand-built jumps exercise both
  `CPSIndex.indexJumps` and `CPSMachine.program`, including the operand and
  join packets of `ParLet` plans. For the lowering itself, see
  `LocalCPS.normalize`: a returning call gets a local continuation, while a
  tail call forwards its own.
- `check_structural_bindings.hs`: run `CPSMachine.step` with an integer
  interpretation. `Split` and `Drop` consume their inputs. `CPSDeadSlots`
  can erase a slot's name and its disposals without changing its position.
  After both arms discard a guard, `CPSStateKey` must still distinguish
  their residual jumps. Compare keys only within one checked program.

These are control checks, not a proof of scalar semantics, aliasing, or
feasibility in any particular source language.
