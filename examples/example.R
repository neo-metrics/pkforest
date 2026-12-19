## Minimal example: simulated data with 10% of examinees having preknowledge
## of the first 10 of 40 items. Produces example-report.md and example-plot.png.
library(pkforest)
d <- sim_pk(n = 1000, n_items = 40, prop_ewp = 0.10, seed = 1)
fit <- pkforest(d$responses, d$rt, seed = 1)
print(fit)
table(flagged = fit$table$flag, preknowledge = d$ewp)
pk_report(fit, "example-report.md")
png("example-plot.png", width = 900, height = 450)
plot(fit)
dev.off()
