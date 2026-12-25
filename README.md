# hardcaml-prism

PRISM chromas written in OCaml with [Hardcaml](https://github.com/janestreet/hardcaml),
compiled straight to the PRISM state table (the STEW words, the `.py` / `.c`
/ `.tab` / `.lst` files the TinyQV PRISM tooling consumes).  No Verilog and
no yosys-prism in the loop.

PRISM is the programmable protocol engine of the Jane Street TinyQV tile
(`ihp-um-janestreet-prism`): a 32-state machine whose every state is a
128-bit word holding six 5-bit input mux selects, two 3-input decision
trees (LUT3 + jump target + 21 outputs each), a default output word, an
auto-increment flag and two 2-input conditional-output LUTs.  The
`tinyqv32.cfg` file of the design repository describes that shape (how many
muxes, which muxes each LUT reads, where every field sits in the word) and
this compiler reads the same file, so a PRISM with a different shape needs
a different cfg, not a different compiler.

## A chroma

```ocaml
module States = struct
  type t = Idle | Start | Data | Data_check | Stop | Start_crc | ...
  [@@deriving sexp_of, compare, enumerate]       (* the order is the state numbering *)
end

let chroma =
  let open Signal in let open States in
  let i = Tinyqv.inputs () and o = Tinyqv.outputs in
  { name = "chroma_uart_tx"
  ; states = (module States)
  ; ctrl_reg = Tinyqv.Cfg0.(to_int { default with shift_en = true; shift_dir = Lsb_first; fifo_dir = Tx })
  ; pinmux_reg = Tinyqv.Pinmux.to_int [ 1, Cond_out 0 ]
  ; default_next = Idle
  ; globals = [ set o.cond_out0 ]                               (* TXD idles high *)
  ; body = (function
      | Idle ->
        if_ ~:(i.fifo_e) [ set o.fifo_op; set o.count1_load; next Start ]
        @@ elif i.host_in0 [ set o.load_crc; set o.count1_load; next Start_crc ]
        @@ []
      | Data ->
        [ o.cond_out0 <-- i.shift_data; set o.count1_step ]       (* any Hardcaml expression *)
        @ when_ i.count1_term [ set o.shift; set o.crc_update; next Data_check ]
      | Data_check -> if_ i.shift_term [ next Stop ] [ next Data ]
      | ... ) }
```

Conditions and output values are ordinary Hardcaml `Signal.t` expressions
over the 32 named inputs (`&:`, `|:`, `~:`, `^:`, `mux2`, ...); `set o` and
`clear o` are the constant cases (`o <-- vdd` / `o <-- gnd` in Hardcaml's
names for the one-bit constants).  The
compiler evaluates every state's expressions over all assignments of the
inputs it reads, so there is no syntactic dialect: anything whose truth
table fits the LUT compiles, anything that does not is an error naming the
state.  State codes are the enumeration order; the "third transition leg"
and "condition on four inputs" cases are compile errors, not silent
rewrites.

Three OCaml facts the ports ran into: `<--`, `&:` and `|:` all sit at
OCaml's comparison precedence, so a compound value needs parentheses
(`o <-- (a &: ~:b)`; the error otherwise is a type error, not a hint);
`if_ c [...] @@ when_ d [...]` nests the `when_` as the else branch (an
`else if`), whereas `@` would run it on both paths; and an alias the
chroma never uses (a Verilog wire declared for the record) must be named
`_name`, or the build fails on an unused variable.

A state that sets no `next` on some path stays there.  `inc` is the one
statement with a hardware meaning: the PRISM's auto-increment, which goes to
the next state and, when that state then matches nothing, *returns* to the
one that set `inc` (the auto-loop; see rule 4 below).  It exists so that
the Verilog library's chromas, several of which rely on that return, can
be written in the DSL with the same behaviour; a new chroma does not need
it, the compiler uses the inc bit by itself where that changes nothing.

## The Verilog front end

`prismc` compiles a chroma written in yosys-prism's Verilog dialect (the
`chromas/chroma_*.v` files of the design repository) with the same compiler,
checks and output files:

```
./_build/default/bin/prismc.exe chroma_uart_tx.v tinyqv32.cfg out/
make verilog          # all 49 of the design repository's chromas, each compared with yosys-prism's table
```

It is a parser for that dialect (module header, localparams, the
`assign` / `wire` aliases of `in_data` and `out_data`, one `always @*` block
with its defaults and the `case` over the state register), not a Verilog
implementation: anything else is an error with a line number.  It lowers
the always block into the same chroma description the DSL builds, with the
dialect's two conventions made explicit:

- a bare `else next_state = <the state declared next>` (with at least one
  conditional leg, and the target's localparam value = this one's + 1, which
  is how yosys-prism decides) becomes `inc`;
- a state with more than two conditional legs is *spilled* as yosys-prism
  spills it: legs 3-4 go into an extra row right after the state, reached
  by inc and returning to the state when nothing matches (a two-clock
  poll), and every later state moves up one row.  The compile reports it.

State codes follow the case order (as yosys-prism's do); a localparam that
disagrees is reported.  Everything behind the parser is shared with the
DSL, so every Verilog chroma gets the lockstep check against an FSM built
from the same parsed description, and its table can be compared with any
other by `tools/table_equiv.py`.

## Layout

| path | what |
|---|---|
| `src/cfg.ml` | parser for yosys-prism's `.cfg` target description |
| `src/dsl.ml` | the statement language (`set`, `clear`, `<--`, `next`, `inc`, `if_`, `elif`, `when_`) and the `chroma` record |
| `src/verilog.ml` | the Verilog front end: tokenizer, parser and lowering of yosys-prism's dialect into a chroma (inc rule, spills) |
| `bin/prismc.ml` | `prismc chroma.v [cfg] [outdir]` |
| `src/tinyqv.ml` | the TinyQV shard: named inputs and outputs, `Cfg0`, `Pinmux` |
| `src/compile.ml` | chroma -> rows: symbolic evaluation, behaviours, inc / tree layout, LUT supports, mux assignment, words |
| `src/emit.ml` | the `.tab`, `.py`, `.c`, `.lst` writers (yosys-prism's formats) |
| `src/prism_core.ml` | a Hardcaml model of the PRISM core's table executor (muxes, LUTs, jump priority, inc / loop_si), built from the cfg and the compiled words |
| `src/fsm.ml` | the chroma as a plain Hardcaml FSM: the reference, with no PRISM encoding in it (only `inc`'s auto-loop, which is part of what the author wrote) |
| `src/lockstep.ml` | runs both in Cyclesim under random inputs; every compile ends with this check |
| `chromas/*.ml` | the chromas, one executable each: `uart_tx.exe <cfg> <outdir>` |
| `tools/table_equiv.py` | cycle-accurate comparison of two compiled tables |

## Use

```
brew install opam && opam init && opam switch create 5.2.1 && \
  opam install dune hardcaml hardcaml_waveterm ppx_jane core stdio
make                 # build
make chromas         # out/chroma_*.{tab,py,c,lst}
make equiv           # against the yosys-prism tables in ../ihp-um-janestreet-prism-main
```

Every compile ends with the lockstep check of the compiled table against the
chroma's own FSM (`lockstep: 20000 cycles, 13 of 13 states visited, 0
mismatches`) and exits 1 on a mismatch.  `PRISM_FAULT=row:bit` flips one
STEW bit before the check, to see the checker catch it.

Drop `out/chroma_<name>.py` into `test/user_peripherals/prism/` of the design
repository and its cocotb test runs on the Hardcaml-compiled table.

## How the compiler lays a state out

1. Run the globals and the state's body symbolically: every output and the
   next state become one Hardcaml expression (an `if_` is a `mux2`).
2. Enumerate the inputs the state reads (at most the number of muxes) and
   evaluate with `Cyclesim`; group the input vectors by (next state,
   static outputs).  Each group is a *behaviour*: the implicit stay (no
   `next` ran), explicit moves, explicit self-jumps.
3. The most common implicit stay is the default output word; the other
   stays and every move are trees.  A tree's LUT is its indicator with the
   earlier trees' vectors as don't-cares (the hardware gives tree 0
   priority); the compiler tries the tree orders until every LUT's support
   fits, then assigns the muxes (one variable per (component, input), a mux
   shared only by the same input; unused muxes select the cfg's `unused`
   input).
4. **inc, exactly as the hardware does it.**  In the PRISM a state with the
   inc bit and no match moves to the next state and remembers itself in
   `loop_si` (unless a chain is already open); a later state without inc
   and no match *returns there* instead of staying (a match anywhere clears
   it).  An explicit `inc` in the chroma means exactly that, and the FSM
   model does the same.  Elsewhere the chroma has plain FSM semantics, so
   the compiler uses the inc bit only where that is invisible: when a state
   has more legs than trees and one leg goes to the next declared state,
   that leg becomes the inc leg provided the chain it starts is sound.  The
   compiler tracks how each state is entered (by jumps only, at the end of
   its own inc chain, either way, or after an explicit `inc`) and lays it
   out accordingly: after its own chain a no-match must be impossible or an
   explicit move back to the chain's start (which then *is* the loop return
   and costs no tree); a state entered both ways must match on every
   vector; its own inc never leads into a state with an explicit `inc`.
   The search backtracks over the whole chain.  Otherwise the leg is a
   tree, and a state with three legs is an error that names it, never a
   silent rewrite.
5. A tree may also stand for the no-match behaviour (stay or inc), taking
   the part of it that some few inputs decide, so that the other legs get
   simpler on what is left: `if (a || !b || !c) X else if (d) Y else X`
   compiles with X on tree 0, Y on tree 1 and X again as the default.
6. A static output that differs between two vectors that both stay is a
   second behaviour and takes a tree (a self-jump); `cond_out` may depend
   on inputs, within two.
7. Rows the source does not define are the `default:` arm, laid out like a
   state: an always-true tree to `default_next`, the globals' outputs
   through the muxes and LUTs when they read inputs.

`tools/table_equiv.py` checks all of this against yosys-prism's tables
cycle-accurately: it runs both tables as the core would (state, loop_si,
loop_valid) from state 0 over every reachable pair and every input vector,
so an inc that changes behaviour is caught (it caught the first version of
rule 4).

## Status (2026-12-25)

The Verilog front end compiles all 49 chromas of the design repository's
library; every table passes the lockstep check and `tools/table_equiv.py`
proves each cycle-equivalent to yosys-prism's table of the same chroma
(encodings differ: tree order, LUT don't-care bits; two `.tab` files are
byte-identical).  Getting there fixed what the first compiler got wrong
about the dialect: the inc rule compares localparam values (sddac declares
LOAD = 4, RUN = 3 and lists LOAD first, so its bare else is a tree), a
jump into a state that is also an inc target makes its no-match
path-dependent (`usb_fs_host` TX_END), and `jtag_master`'s STATE_NEXT is
the library's one spilled state.

The ported chromas live with the competition entry, in the design
repository's `chromas_hardcaml/` (its Makefile clones and installs this
compiler with `make hardcaml`, via `make install` here: the `prism_chroma`
library, `prismc` and `prism_table_equiv` go into the opam switch);
`chromas/*.ml` here is the same set, kept as the regression suite.

All 49 chromas of the library are also ported to the DSL (`chromas/*.ml`,
about 11,000 lines, a third of them the Verilog's comments carried over in
full); every port is lockstep-clean, cycle-equivalent to the yosys-prism
table, and CFG0 / PINMUX match (`make equiv`).  `jtag_master` carries its
spilled row as an explicit state.  The design repository's cocotb tests
pass on Hardcaml tables for `uart_tx`, `can_tx` (DSL) and `onewire`,
`jtag_master`, `lin_slave` (Verilog front end).

The core model (`Prism_core`) is the executor only: the muxes, LUTs, jump
priority and inc / loop_si registers.  The datapath (counters, shifter,
FIFOs, CRC) is not modelled, so the lockstep check drives the 32 inputs at
random; it verifies the compiler, not the chroma.  Formal equivalence with
`hardcaml_verify` (installed) is the next step: its `Sec` wants identical
registers in both circuits, so the proof needs a miter over the executor
and the FSM with the loop registers as free variables, or a bounded check.
Also next: a `.cfg`-driven generator for the `Tinyqv` input / output names.
