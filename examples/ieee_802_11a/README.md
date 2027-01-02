# ieee_802_11a: bit-level stages of an OFDM transmit chain

Six stages that turn the bits of a frame into constellation points, each
written as a standalone `.marigold` file in `programs/`. The collection is
named for IEEE Std 802.11a™-1999, whose Clause 17 defines an OFDM physical
layer. The standard was not opened or consulted while these programs were
written. The collection follows ETSI TS 101 475 clauses 5.2 to 5.5;
believed to match IEEE Std 802.11a-1999 Clause 17, not verified against it.
The belief rests on [#503][i503]'s account of the two physical layers, not
on a comparison of the texts.

The collection is part of [#503][i503] and has the three purposes
[#498][i498] gives: a regression corpus for the analyzer and the CI benches,
examples of Marigold written as stream pipelines, and a way to find
language gaps.

## Sources and what is taken from them

- [ETSI TS 101 475 V1.3.1][etsi] (HIPERLAN Type 2, physical layer) is free
  to download and is the only source of the five physical-layer stages. Its
  clauses 5.2 to 5.5 define the scrambler, the convolutional code, the
  puncturing, the interleaver and the mapping. Symbol sizes per modulation
  come from clause 5.1, table 1. Each `docs/<name>.md` names the clause,
  table or figure it follows.
- [RFC 1662][rfc1662] is the source of `frame_check_sequence`. That member
  does not come from Clause 17 or from the ETSI document: a frame check
  sequence belongs to the medium access control layer. The program computes
  the 32-bit frame check sequence of RFC 1662. That the 802.11 frame check
  sequence has the same polynomial, preset, complement and bit order is
  believed, not verified.
- [IEEE Std 802.11a-1999][ieee] is sold by IEEE and was not opened. IEEE's
  [terms][ieee-terms] forbid using material from its standards with
  artificial intelligence systems without its written consent, and a
  coding agent wrote these programs. So nothing was read or used from any
  IEEE standard, its annexes, or any draft or copy of one: no text, table,
  figure or test vector.

Wikipedia has an article on the standard, [IEEE 802.11a-1999][wp-ieee], and
one on the ETSI system, [HiperLAN][wp-hiperlan]. Both are linked for
orientation; neither was used as a source.

ETSI TS 101 475 carries a copyright notice under which no part of it may be
reproduced, in any medium, without ETSI's written permission. Nothing from it
is reproduced here. The programs and these pages state each rule in their own
words and point to the clause. The interleaver's two permutations are restated
as row and column arithmetic on a table of 16 columns, which is not the form
the clause gives them in. RFC 1662's table and C listings are not copied
either. Its generator polynomial is used as a fact, and the tests build what
they need from the polynomial's exponents.

Every input file is random bits written by a seeded generator in the tests.
Each file is drawn independently. No program's output is another's input,
although the sizes follow one frame of 84 symbols down the chain. No expected
value comes from a standard. Expected values come from oracles in the tests
that compute the same thing by a different method, and from properties such as
"scrambling twice restores the bits". The scrambler's initial state is this
collection's own choice. It differs from the one in the example of ETSI clause
5.2. [#503][i503] asks that it also differ from an example it says is in an
annex of the IEEE standard. That is not checked, because the standard was not
opened. One worked example of ETSI clause 5.2 was used once, outside the
tests, to check the scrambler's bit order; it is not reproduced and no test
uses it (see `docs/data_scrambler.md`).

## Licence and trademark

The programs here are original Marigold code under this repository's
licence.

IEEE and 802 are registered trademarks, and 802.11a is a trademark, of the
Institute of Electrical and Electronics Engineers, Inc., (IEEE). These
examples are not endorsed or approved by the IEEE. The project is not
affiliated with or endorsed by IEEE or ETSI, and does not claim that any
program conforms to a standard.

## The six members

A member is implemented when `programs/<program>.marigold` exists. The
order is the order of the transmit chain.

| Program                 | Status     | Removed by          | Reference    |
| ----------------------- | ---------- | ------------------- | ------------ |
| `frame_check_sequence`  | program    |                     | RFC 1662 3.1 |
| `data_scrambler`        | gap report | [#502][i502] S1     | ETSI 5.2     |
| `convolutional_encoder` | gap report | [#502][i502] S1, S5 | ETSI 5.3.1.1 |
| `puncture`              | workaround | [#499][i499] E7     | ETSI 5.3.2   |
| `interleaver`           | gap report | [#502][i502] S3, S5 | ETSI 5.4     |
| `constellation_mapper`  | workaround | [#502][i502] S3     | ETSI 5.5     |

"ETSI 5.2" is clause 5.2 of [ETSI TS 101 475][etsi]. "RFC 1662 3.1" is
section 3.1 of [RFC 1662][rfc1662], with its appendix C. A comma means both
proposals are needed. For `puncture`, E7 removes the position column; the
analyzer's count stays `0 to $n`, which is its intended answer for a
`filter`. `constellation_mapper` returns integer levels and leaves out the
scale factor until a struct can hold an `f64` ([#519][i519]). The statuses
are the ones [#503][i503] defines:

- A program computes what its source defines.
- A workaround runs and computes what its source defines, apart from what its
  page lists as left out, but a column of its data file does a job the
  language cannot: the position of each coded bit for `puncture`, the grouping
  into fours for `constellation_mapper`.
- A gap report is the nearest program that runs. It computes less than its
  source defines, and a test pins what the analyzer reports. The three here
  are state machines or block buffers written as a `fold`, which emits once,
  at the end of the input. `data_scrambler` and `convolutional_encoder` return
  the state after the last bit. `interleaver` returns the last symbol. Their
  tests recover the stream the program does not emit by running it on prefixes
  of an input. `data_scrambler` and `convolutional_encoder` run on every
  prefix of short random files and on 48 sampled prefixes of their instance,
  48 each. `interleaver` runs on every whole-symbol prefix of its instance and
  of random files of 1 to 3 symbols. `interleaver` also takes each bit's
  position from an `index` column.

The collection leaves out these parts of clauses 5.2 to 5.5:

- the rule that derives the scrambler's initial state from a frame counter;
- the first puncturing scheme, P1, and the code rate 9/16;
- every modulation other than 16QAM in `constellation_mapper`;
- the division by the normalisation factor in `constellation_mapper`,
  which returns integer levels ([#519][i519]);
- every symbol size other than 192 coded bits, the 16QAM size, in
  `interleaver`. Its two permutation functions take the sizes as arguments
  and are tested for the four modulations of clause 5.1, table 1.

Nothing that only the IEEE standard defines is implemented.

Each program declares its own `enum Bit`, because a program cannot import a
declaration from a sibling file ([#502][i502], "Not proposed"). The enum
rejects a value other than 0 or 1 when the file is read. A `u8` column
would accept 2, and a bounded column such as `uint[0, 1]` is not checked
when it is read ([#517][i517]).

## Layout

Adding a member adds these files and one row to the table above, and
changes the count in `tests/layout.rs`. A change of status edits the row
and the Status line of the program's page.

| File                       | Holds                                     |
| -------------------------- | ----------------------------------------- |
| `programs/<name>.marigold` | the program                               |
| `programs/<name>/`         | data the program reads with `read_file`   |
| `tests/<name>.rs`          | generator, oracle, run and analyzer tests |
| `docs/<name>.md`           | documentation of the program              |

`build.rs` calls the helper shared by the example collections,
`examples/collection_build`. It finds every `programs/*.marigold` and
generates a module `ieee_802_11a::<name>` with the program's structs, enums
and functions as public items, `run()`, `run_in(dir)`, `SOURCE` and
`INSTANCE_DIR`, and a Criterion benchmark named `<name>` in
`ieee_802_11a_bench`. The item type of `run()` is the return type of the
last `map` or `fold` function of the stream, a stage every program here
has; the docs of `Collection::generate` in the helper give the rule for
other streams. Every program here reads a file, so every `tests/<name>.rs`
starts with `#![cfg(feature = "io")]`.

The bench does not exercise the codegen of the runtime feature it is built
with: the helper always emits the single-future code, so `--features tokio`
changes the runtime the stream runs on and not the generated code. Under
Cargo resolver 2, `m!` also emits the single-future code with `tokio` or
`async-std` on ([#523][i523]), so the bench measures the code that `m!`
users get.

`tests/layout.rs` fails if a program is not in the table above or lacks its
test or documentation file. `tests/common/mod.rs` holds the seeded
generator, the CSV helpers and the wrapper around
`marigold_analyze_with_sizes` that the tests share.

Each instance in `programs/<name>/` is written by a generator in
`tests/<name>.rs`, and its test
`committed_instance_is_what_the_generator_writes` fails if the committed
file is not what the generator writes. Each instance pushes at least
10,000 items through its stream, as [#498][i498] requires of a bench. To
write the files again:

```sh
IEEE_802_11A_WRITE_INSTANCES=1 cargo test -p ieee_802_11a --all-features
```

## Running

```sh
cargo test -p ieee_802_11a --all-features
cargo bench -p ieee_802_11a --bench ieee_802_11a_bench --features tokio,io
```

Without `io`, no program is built or tested. The bench runs locally with
the command above. No CI workflow runs it yet: that wiring follows in a
separate pull request under [#503][i503].

## References

European Telecommunications Standards Institute. (2001). *Broadband Radio
Access Networks (BRAN); HIPERLAN Type 2; Physical (PHY) layer* (ETSI TS
101 475 V1.3.1).
<https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf>

Institute of Electrical and Electronics Engineers. (1999). *IEEE standard
for telecommunications and information exchange between systems - LAN/MAN
specific requirements - Part 11: Wireless medium access control (MAC) and
physical layer (PHY) specifications: High speed physical layer in the 5 GHz
band* (IEEE Std 802.11a-1999). <https://doi.org/10.1109/IEEESTD.1999.90606>

Simpson, W. (Ed.). (1994). *PPP in HDLC-like framing* (RFC 1662). RFC
Editor. <https://doi.org/10.17487/RFC1662>

[etsi]: https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf
[ieee]: https://standards.ieee.org/ieee/802.11a/1165/
[ieee-terms]: https://standards.ieee.org/ipr/disclaimers/
[rfc1662]: https://doi.org/10.17487/RFC1662
[wp-ieee]: https://en.wikipedia.org/wiki/IEEE_802.11a-1999
[wp-hiperlan]: https://en.wikipedia.org/wiki/HiperLAN
[i498]: https://github.com/DominicBurkart/marigold/issues/498
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
[i517]: https://github.com/DominicBurkart/marigold/issues/517
[i519]: https://github.com/DominicBurkart/marigold/issues/519
[i523]: https://github.com/DominicBurkart/marigold/pull/523
