# F-POP Level-Off ablations

Build single-core DefaultConfig with WITH_CONSTANTIN=1. Add `--cst-file scripts/fpop/level.cst` to the simulator invocation for the control or substitute one of the other 12 files. Check the printed `fpop` values at startup. All files target hart 0.

fpopKeep0 bits 1,4,5 = Stride, VBOP, PBOP: pin active on every mature transition from reset, do not bypass other hardware limits. fpopProbeMask0=15/7/3 permits one in 16/8/4 consumed closed source cycles. fpopRefill0=4/1/0 changes the minimum pure refills, retaining issue>=4 and valid latency. fpopPositive0=1 immediately reopens to level 2 at epoch end on positive accumulated PE while closed, even without maturity. fpopTimeout0=16 reopens after 16 closed epochs; fpopMagnitude0=1 promotes by two (saturating at 3) on mature PE >= latencyAvg > 0; negative steps unchanged. Forced updates consume accumulated evidence. All knobs other than Keep apply to all controlled sources.
