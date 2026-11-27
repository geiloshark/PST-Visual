---
name: Simulation memory constraints
description: Preserve scientific behaviour when reducing projection and shape-estimation memory.
---

Memory reductions must preserve fixed-seed simulation results and estimation settings. Do not reduce sample counts, iterations, or equilibrium horizons silently.

**Why:** The user reported excessive RAM use in pstom simulations and explicitly included shape estimation in the investigation; reducing statistical precision is not an equivalent fix.

**How to apply:** Prefer reducing temporary storage and releasing optimisation resources. Keep shape estimation's safe-mode recompilation enabled by default: changing maturity or selectivity can change the taped model structure. Distinguish mocked lifecycle checks from numerical verification with real RTMB.

In `pdyn()`, preserve the harvest function's existing environment behaviour;
limit memory changes to storage unless a behavioural change is explicitly agreed.

**Why:** Restoring the original harvest-function environment as a memory
optimisation broke code that depends on the returned function resolving the
simulation object. The user explicitly requested reverting non-memory changes.

**How to apply:** Test the real default harvest function after `pdyn()` returns,
not just a constant-function fixture. Do not remove captured environments solely
because they retain large arrays without checking the function's dependencies.
