# Test semantics

Status: the first three sections are implemented, with `marigold test`. The
sections marked V2 or V5, and the ledger section, are proposed and do not parse
today.

## A test is a stream

A test is one or more pipelines that end in an assertion. There is no second
language: stages and functions are the ones programs already use.

```marigold
fn double(x: u16) -> u32 { x as u32 * 2 }
fn is_even(x: &u32) -> bool { x % 2 == 0 }

test "double gives even numbers" {
  any(uint[0, 1000]).map(double).expect_all(is_even)
}
```

`test "name" { ... }` is a top-level form. `marigold test file.marigold` runs
every test and exits with status 1 if one fails. `run`, `build`, `install`, `emit`
and `m!` generate no code for test blocks, so a test cannot change what a
program does. Functions, structs, enums and stream variables declared outside
a test are visible inside it.

## Assertion sinks

An assertion sink is an output function that is only allowed inside a test.

| Sink | Passes when |
| --- | --- |
| `expect_all(pred)` | `pred` is true for every item |
| `expect_none(pred)` | `pred` is true for no item |
| `expect_count(n)` | the stream has exactly `n` items |
| `expect_eq(stream)` | both streams yield equal items in the same order |

A failure names the test and the sink's line and column, and says what broke
it: for `expect_all` and `expect_none` the first such item and its position,
for `expect_count` the number found, for `expect_eq` the first difference. Items
are compared and shown in their `Debug` form. A panic fails the assertion.

A predicate is a function in the same file with one parameter that returns
`bool`. `expect_all` and `expect_none` pass on an empty stream.

## Generators

`any(T)` is a source of values of `T`. Every Marigold type is bounded, so the
generator comes from the type and users write none.

- If the type has no more values than the case budget (default 1024), every
  value is produced, in order, and the run is exhaustive.
- Otherwise the bounds, values next to them, zero, and seeded samples up to
  the budget are produced. The seed is printed and `--seed` replays it.
- Values are produced in ascending order, so the first failing item is the
  smallest failing case that was tried.

`any(int[a, b])` yields the same Rust type as a struct field with that bound:
the smallest that holds it, unsigned if `a` is not negative.

V1 supports `bool`, `int[min, max]` and `uint[min, max]` with literal bounds.
Enums, structs and `list<T>[N]` follow. Shrinking of composite values is
needed once they exist.

## Bounded checking of the same test (V2)

A test of the form `any(T).map(f)...expect_all(p)`, with only stateless
stages, is also a Kani harness: `kani::any()` restricted to `T`, then the same
calls. `marigold test --bounded` will generate and run these. The result is
"holds for every value of `T`" instead of "held for the values tried".

Pipelines with async stages, collecting stages or I/O are not lowered, and the
command says which tests it skipped.

## Model-based properties (V2)

A stateful component is compared with a smaller model written as a `scan`
([#502](https://github.com/DominicBurkart/marigold/issues/502), S1):

```marigold
test "cache matches its model" {
  ops = any(list<Op>[32])
  ops.flatten().scan(empty_model, model_step)
    .expect_eq(ops.flatten().scan(empty_cache, cache_step))
}
```

## Contracts (V5)

Once functions are written in the native expression language
([gap 4](https://github.com/DominicBurkart/marigold/issues/555)), they can
declare `requires` and `ensures`, and state can declare `invariant`. Tests
check them at run time, and `marigold emit --lean` states them as theorems.

## Ledger

A test can name an entry of `tests/invariants.toml`:

```marigold
test "count is exact" covers "permutations-count" { ... }
```

`marigold test --ledger` reports which entries the tests cover.
