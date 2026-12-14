# DEBUG.md

## 1. Trace table

| Task | Symptom (input → output)                                                                    | Hypothesis                                         | Localisation                | Fix                                                     | Regression test          |
| ---- | ------------------------------------------------------------------------------------------- | -------------------------------------------------- | --------------------------- | ------------------------------------------------------- | ------------------------ |
| 1    | `occurs 3 (Node (Leaf 3) 5 (Leaf 8))` → `False`, expected `True`                            | `<` branch searches the wrong subtree              | `occurs`, guard `x < v`     | `occurs x r` → `occurs x l`                             | `t2`                     |
| 1    | `occurs 8 (Node (Leaf 3) 5 (Leaf 8))` → `False`, expected `True`                            | `otherwise` branch also swapped                    | `occurs`, guard `otherwise` | `occurs x l` → `occurs x r`                             | `t3`, `t5` (single leaf) |
| 2    | `flatten (Node (Leaf 3) 5 (Leaf 8))` → `[8,5,3]`, expected `[3,5,8]`                        | combining lambda uses right, value, left           | `flatten` lambda            | `\l v r -> l ++ [v] ++ r`                               | `t6`                     |
| 4    | `getForm (Not (Not (Var 'X')))` → `"negative"`, expected `"positive"`                       | counting negations ignores parity                  | `negCount`                  | thread a polarity `Bool` through `polarity`             | `t10`, `prop_agrees`     |
| 4    | `getForm (Imply (Imply (Var 'p') (Var 'q')) (Var 'r'))`: count is 2, but expected `"mixed"` | whole `Imply` counted as a negation                | `negCount` (`Imply` case)   | only the first argument of `Imply` flips polarity       | `t11`, `prop_agrees`     |
| 6    | `plug (Leaf 1) [L]` → `Node (Leaf 1) (Leaf 1)`, expected `Node (Leaf 1) (Leaf 2)`           | crumb holds no sibling, so `plug` reuses the focus | `plug`                      | crumbs `LeftCrumb r` / `RightCrumb l` store the sibling | `LTreeTests.tPlug`       |
| 7    | `goDown` on `[[1,2],[3,4]]` from row 0, col 1 → focus `2`, expected `3` at (1,0)            | destination row never becomes the focus            | `goDown`                    | `zipUp` the old row, `zipDown` the new row              | `t19`, `t20`             |
| 7    | given `goLeft` on `(([1,2],[]),[],[])` moves right                                          | `goLeft` and `goRight` are swapped                 | `goLeft`                    | pop from `xs` onto `ys`                                 | `t18`, `t21`             |
| 7    | `goUp` from row 1 loses the destination row (`tail uss`)                                    | same cause as `goDown`                             | `goUp`                      | `zipUp` the old row, `zipDown` the new row              | `t19`, `t22`             |

Checked and found correct (no fault rows): Task 1 "fault 3" (both constructors covered, `otherwise` is `True`), Task 2 `foldTree` (type matches the constructors, argument order correct), Task 3 fold type and `size` (`size (Add (Val 1) (Val 2)) = 3`), and Task 5 (both instances satisfy the functor laws).
Task 6 tests are in `LTreeTests.hs`; all other tests are in `Tests.hs`.

## 2. Teardown write-up

The most instructive artefact was the Task 6 zipper, because its "working" status hid the most. The original `plug` passed the tests, but the tests only checked `fromZipper (toZipper t) == t`. `toZipper t` is `(t, [])`, so `plug` never used its broken equations. The tests exercised the one path that cannot fail. Moving first and then rebuilding (`goLeft`, then `fromZipper` on `Node (Leaf 1) (Leaf 2)`) returned `Node (Leaf 1) (Leaf 1)`.

The design decision behind the bug was a crumb that records only a direction (`L` or `R`). LTree's `Node` has no value field, so nothing remains to identify what was left behind. The principle is **information sufficiency**: a zipper's context must hold enough to rebuild the whole structure. The minimal extra datum is the sibling subtree. Once the crumb carries it, `plug` is a direct inverse of `goLeft` and `goRight`.

The second decision was in Task 4, where `getForm` counted negations. It passed every test with at most one negation on any path, because count and parity agree there. The flaw is that polarity belongs to each variable occurrence. A global count cannot be built from the answers for the sub-formulas. The principle is **compositionality**: each constructor should say only how it changes polarity for its children (`Not` flips, `And` does nothing, `Imply` flips its first argument only). Threading a `Bool` does this and makes `polarity` return data that can be tested directly. The property test then compared it against an independent path-walking reference.

The third decision was in Task 7: out-of-range moves were silent no-ops, and `goUp` and `goDown` skipped row conversion. I chose to clamp, which makes navigation **total**, so any move sequence is safe to run and the invariant "the flattened grid never changes" can be tested exhaustively. The cost is that `goRight . goLeft == id` fails at edges, so that law is only tested in the interior. A partial version (`Maybe` or errors) is more honest but pushes failure handling onto every caller.

The common lesson is that a test suite can only vouch for the paths it exercises. In all three cases the code looked fine because the tests used the easy path: no navigation, at most one negation, or no vertical moves. The faults surfaced only after I built a smallest failing input and hand-evaluated it.

## 3. Stretch: critique-and-refine on `getForm`

**Code critiqued:**

```haskell
getForm p = case map snd (polarity True p) of
  ps | null ps || (or ps && not (and ps)) -> "mixed"
     | and ps -> "positive"
     | otherwise -> "negative"
```

**(a) Critique received**

1. The first guard merges two unrelated cases (no variables, and mixed polarity) into one condition, which is hard to read.
2. A formula with no variables, such as `Const True`, returns `"mixed"`, which is arguably misleading.
3. `polarity` returns `(Char, Bool)` pairs and `getForm` throws the `Char` away. Return only `Bool`s.
4. Nothing tests the same variable appearing in both polarities, such as `And (Var 'p') (Not (Var 'p'))`.
5. Rewrite `Imply p q` as `Or (Not p) q` and drop the `Imply` case.

**(b) Accepted and rejected**

- **Accepted 1:** I split the guards so each case has its own line. This is a readability gain with no change in behaviour.
- **Rejected 2:** the original code returned `"mixed"` for no variables, and the brief only defines three outputs. Adding `"constant"` would change the spec, so I kept `"mixed"` and documented it.
- **Rejected 3:** the `Char` costs nothing, and it makes `polarity` testable by variable (for example, checking that `p` is negative).
- **Accepted 4:** this is a real gap in my tests. A variable appearing in both polarities must give `"mixed"`.
- **Rejected 5:** the `Prop` type has no `Or`, and the brief explicitly calls `Imply`'s first argument a negation site.

**(c) Refined code and new tests**

```haskell
getForm :: Prop -> String
getForm p
  | null ps     = "mixed"      -- no variables: keeps original behaviour
  | and ps      = "positive"
  | not (or ps) = "negative"
  | otherwise   = "mixed"
  where ps = map snd (polarity True p)

t23 = getForm (And (Var 'p') (Not (Var 'p'))) == "mixed"  -- same variable, both polarities
t24 = getForm (Const True) == "mixed"                     -- documents the no-variable case
```

`t23` and `t24` were added to `Tests.hs` and pass, and `prop_agrees` still prints `True` after the refactor.
