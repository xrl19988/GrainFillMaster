


# Version Info
## V3
1. Integrated `shinyglass` to improve the user interface and visual appearance.
2. Fixed errors in the calculation of `t1` and `t2` in grain-filling curve fitting:
   - `t1`: Changed from `(log(b) - 1.371) / c` to `(log(b) - 1.317) / c`.
   - `t2`: Changed from `(log(b) + 1.371) / c` to `(log(b) + 1.317) / c`.