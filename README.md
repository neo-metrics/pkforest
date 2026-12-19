<p>
  <a href="https://github.com/neo-metrics">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="man/figures/neo-metrics-logo-dark.svg">
      <img src="man/figures/neo-metrics-logo.svg" alt="neo-metrics" height="36">
    </picture>
  </a>
</p>

# pkforest

Machine learning detection of item preknowledge from item responses and
response times, when the compromised items are unknown and no examinees are
labelled as cheaters.

## What it does

- Fits a two-parameter logistic model to the responses and the lognormal
  model (van der Linden, 2006) to the log response times, and gives every
  examinee-by-item pair a *fast-correct index* (faster and more accurate
  than the model predicts).
- Scores examinees with one of three learners:
  - `"self-training"` (default): isolation forest scores, then cross-fitted
    self-training that learns which items carry the preknowledge;
  - `"isolation"`: an isolation forest alone (Liu et al., 2008; Hariri et
    al., 2021), the learner used by Smith et al. (2027);
  - `"supervised"`: a random forest trained on simulated data with synthetic
    preknowledge on a suspected item set.
- Sets the cutoff without labels: data sets without preknowledge are
  simulated from the fitted model and scored the same way, so every examinee
  gets an empirical p-value (Benjamini-Hochberg adjusted by default).
- Ranks items by how much faster and more accurate the flagged examinees
  were on them.
- Writes a Markdown report that cites its sources with page numbers and
  original statements (`pk_references()`).

## Installation

```r
# install.packages("remotes")
remotes::install_github("neo-metrics/pkforest", build_vignettes = TRUE)
```

Or from a source tarball:

```r
install.packages("pkforest_0.1.0.tar.gz", repos = NULL, type = "source")
```

pkforest needs R (>= 4.0.0) and the ranger package.

## Example

```r
library(pkforest)
d <- sim_pk(n = 1000, n_items = 40, prop_ewp = 0.10, seed = 1)
fit <- pkforest(d$responses, d$rt, seed = 1)
fit
table(flagged = fit$table$flag, preknowledge = d$ewp)
plot(fit)
pk_report(fit, "report.md")
```

With your own data, `responses` is a 0/1 matrix and `rt` a matrix of
response times in seconds, examinees in rows and items in columns, in the
same order. Missing values are allowed.

## Simulation summary (version 0.1.0)

20 data sets per condition; a quarter of the items compromised; examinees
with preknowledge answer them correctly with probability .90 and with log
time 0.7 shorter. Script and results in `simulation/`.

- No preknowledge: no examinee flagged in any of the 280 null data sets,
  including 3PL data that the 2PL does not fit.
- 40 items, self-training: 56% to 91% of examinees with preknowledge
  flagged, false discovery proportion 2.1% to 4.5%; the top-ranked items
  were the compromised ones in 92% to 100% of cases.
- 20 items: 2% to 31% flagged. Short tests are the main limitation.

A flag is statistical evidence of unexpectedly fast and accurate responding
on a set of items, not proof of misconduct.

## Files

- `examples/example.R`: the example above; `examples/example-report.md`
  and `examples/example-plot.png` are its output.
- `examples/simulasi_pkforest.R`: a full simulation script with comments in
  Indonesian (data generation, analysis, evaluation against the truth,
  replications).
- `simulation/`: the simulation study script and summary table.

## References

See `pk_references()` for each source with the page and original statement
the package relies on.

- Hariri, S., Carrasco Kind, M., & Brunner, R. J. (2021). Extended isolation
  forest. *IEEE Transactions on Knowledge and Data Engineering, 33*(4),
  1479-1489.
- Liu, F. T., Ting, K. M., & Zhou, Z.-H. (2008). Isolation forest. In
  *Proceedings of the Eighth IEEE International Conference on Data Mining*
  (pp. 413-422).
- Pan, Y. (2022). *Detecting item preknowledge using machine learning
  techniques* [Doctoral dissertation, University of Wisconsin-Madison].
- Smith, N. R., Keller, L. A., Feinberg, R. A., & Liu, C. (2027). Few and
  different: Detecting examinees with preknowledge using extended isolation
  forests. *Applied Psychological Measurement, 51*(1), 23-42.
  https://doi.org/10.1177/01466216251320403 (first published online
  February 20, 2025)
- van der Linden, W. J. (2006). A lognormal model for response times on test
  items. *Journal of Educational and Behavioral Statistics, 31*(2), 181-204.
- Wright, M. N., & Ziegler, A. (2017). ranger: A fast implementation of
  random forests for high dimensional data in C++ and R. *Journal of
  Statistical Software, 77*(1), 1-17.

## License

GPL (>= 3)
