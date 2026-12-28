# reach.validate: Claude Code guide

## Scope

Model validation only: comparing simulated and corrected flow with what was observed.

- Quality control of gauge data belongs to `reach.io`. reach.validate may read QC flags; it never
  sets them.
- Models and calibration belong to `reach.hydro`; forecast correction to `reach.postproc`.
- reach.validate fetches nothing and runs no model. It takes series it is given.
- Before adding a score, check that `reach.hydro` or another reach package does not already
  define it. Settle the owner first, then move the code and compare results before and after.

## Dependencies

The only reach packages it may use are `reach.utils` and `reach.viz`, for the chart style.
`R/style.R` names the colours; no other file holds one. The rules are in `flode`, under
`inst/architecture`, and every pull request is checked against them.

## Conventions

- R (>= 4.1). Functions take plain vectors and data frames.
- Times in UTC; flow in m3/s.
- Every R file starts with the Flode header block, as in `R/utils.R`.
- `.check()` for argument checks: a plain message, no call.
- UK English, plain prose: no em dashes, no exclamation marks.

## Testing

```r
devtools::test()
devtools::document()
```

Expected values in tests come from a closed form or a hand calculation stated in the test, never
from running the code and pasting its output. Every bug fix gets a regression test that fails on
the old code. Tests use open or synthetic data only.
