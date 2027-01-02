# Deterministic simulation

Status: design (V2). Must exist before the first release that ships
`std.net`.

## Effect boundary

Every effect goes through one `Runtime` trait in `marigold-impl`: network,
DNS, clock, timers, entropy, spawn, channels, signals and the number of
parallel tasks. Two providers implement it: the real one on tokio, and `sim`.

Generated code and the standard library call no effect directly. Today they
do, in these places:

- `marigold-impl/src/run_stream.rs` spawns, and sizes its channel by
  `num_cpus`.
- `marigold-impl/src/keep_first_n.rs` and `multi_consumer_stream.rs` spawn.
- `marigold-grammar/src/pest_ast_builder.rs` writes
  `buffered(2 * (num_cpus - 1))` into generated `map` and `filter` stages.

`sim` is written in this repository: one thread, a seeded choice of the next
runnable task, a timer wheel and an in-memory duplex with fault hooks. It has
no OS dependency, so it runs on wasm and in the playground.

A capability ([#554](https://github.com/DominicBurkart/marigold/issues/554))
is then an interface, and the target or the test supplies the provider. A
server tested under `sim` needs no real `net`.

## Use in the language

```marigold
test "echo answers every line" under sim(seeds=1000,
                                         faults=[delay, partial_write, reset]) {
  client = memory.connect(echo_server)
  any(list<string[64]>[16]).flatten().write_to(client)
  client.lines(max=1kb).expect_eq_input()
}
```

A failure prints the seed and the schedule's event trace. `--seed` replays it
exactly.

## Faults

`delay`, `partial_read`, `partial_write`, `reorder` (datagrams), `drop`,
`reset`, `half_close`, `accept_failure`, `dns_failure`, `slow_consumer`,
`shutdown_signal`. Each is off unless the test names it.

## Monitors

These are checked in every `sim` run without user code:

1. Every admitted request gets exactly one terminal outcome.
2. Requests in flight never exceed `max_in_flight`.
3. Nothing is delivered for a request after it ends.
4. A deadline fires at its virtual instant.
5. Every handle is closed when the program exits.
6. No runnable task and no pending timer, with work outstanding, is reported
   as a deadlock.

Monitors 1 to 3 use the same state machines that `marigold-proto` proves (see
[verification.md](verification.md)).

## Hand-written concurrency

`multi_consumer_stream.rs` and `keep_first_n.rs` are checked with shuttle or
loom as dev-dependencies. They are the kind of code where
[#461](https://github.com/DominicBurkart/marigold/issues/461) appeared: a bug
that shows only when chunks run concurrently.
