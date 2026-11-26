---
name: Simulation memory constraints
description: Preserve scientific behaviour when reducing projection and shape-estimation memory.
---

Memory reductions must preserve fixed-seed simulation results and estimation settings. Do not reduce sample counts, iterations, or equilibrium horizons silently.

**Why:** The user reported excessive RAM use in pstom simulations and explicitly included shape estimation in the investigation; reducing statistical precision is not an equivalent fix.

**How to apply:** Prefer reducing temporary storage and releasing optimisation resources. Keep shape estimation's safe-mode recompilation enabled by default: changing maturity or selectivity can change the taped model structure. Distinguish mocked lifecycle checks from numerical verification with real RTMB.
