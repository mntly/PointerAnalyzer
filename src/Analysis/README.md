# Analysis

This directory contains the core implementation of modular analysis such as evaluating exprs and stmts.

- [`Analyzer.fs`](./Analyzer.fs) analysis one function by traversing its SSA CFG.
- [`StmtEval.fs`](./StmtEval.fs) evaluates SSA statements according to [Statment Transfer Semantics](../docs/DomainDefinition.pdf)
- [`ExprEval.fs`](./ExprEval.fs) recursively evaluates expressions and creates type constraints according to [Expr Evaluation semantics](../docs/DomainDefinition.pdf)

## PHI constraints

Only evaluating a non-memory PHI constructs its equality. An ordinary PHI adds its equality if its destination is live according to pre-analysis. A possible ABI argument/return PHI saves its equality until actual consumption, independently of its sources' liveness. PHI value joins and current register/stack-slot updates still run even when its equality is not activated.

`Domain/PhiTracking.fs` keeps per-path records only for copies and PHIs. Register copies and tracked loads/stores forward the value's pending relationships. Other operations immediately consume their operands. A dead arithmetic result can therefore still activate its operand PHI, an intentional efficiency tradeoff.

Successful summary argument binding consumes only the selected arguments. The highest parameter index determines the slot bound, supporting sparse summaries. Unknown callees conservatively consume possible inputs. Syscalls consume their selected inputs, and return leaves consume every platform-defined possible return register, including wide-integer and floating-point components.

Demand is remembered for forward references and propagated across CFG traversal. When a PHI is encountered later, it activates immediately if already demanded. Immutable pending records are retained per path; joins reconcile recorded nodes with demand discovered on another path. Activation preserves the PHI's original constraint provenance.
