# reach.validate

**How well a model matches what was observed.**

reach.validate will compare simulated and corrected river flow with observed flow. It is part of
the reach.* family of R packages, which [`flode`](https://github.com/JonPayneEA/flode) brings
together.

**Status:** a skeleton. It has no scores or other user functions yet.

## Scope

| Work | Package |
|---|---|
| Checking models against observations | **`reach.validate`** |
| Quality control of gauge data | [`reach.io`](https://github.com/JonPayneEA/reach.io) |
| Running and calibrating the PDM | [`reach.hydro`](https://github.com/JonPayneEA/reach.hydro) |
| Correcting forecasts | [`reach.postproc`](https://github.com/JonPayneEA/reach.postproc) |

`reach.hydro` already scores its calibrations. Which package owns those scores is to be settled
before any are written here, so the same score is never defined twice.

## Installation

```r
# install.packages("remotes")
remotes::install_github("JonPayneEA/reach.validate")
```

## Licence

GPL 3.
