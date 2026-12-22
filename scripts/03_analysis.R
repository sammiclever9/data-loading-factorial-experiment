# 03_analysis.R: planned analysis of the 2x2x2 load-time experiment.
# Run from the project folder (the one containing scripts/ and results/).

stopifnot(file.exists("results/timings.csv"))
tm <- read.csv("results/timings.csv")

# Check the data before modelling
stopifnot(nrow(tm) == 40, !anyDuplicated(tm$run), all(tm$seconds > 0))
stopifnot(all(tm$n_rows == tm$rows),
          all(tm$n_cols == ifelse(tm$columns == "two", 2, 20)))

# Code each factor: high level = +1 (Parquet, all columns, 1,000,000 rows)
tm$fmt <- ifelse(tm$format == "parquet", 1, -1)
tm$col <- ifelse(tm$columns == "all", 1, -1)
tm$row <- ifelse(tm$rows == 1000000, 1, -1)
tm$block <- factor(tm$block)

# Planned model: block plus all factor interactions on the log scale
fit <- lm(log(seconds) ~ block + fmt * col * row, data = tm)

# Convert each term to a ratio (high vs low level) with a 95% CI.
# Factor 2^k: 2 for main effects, 4 for two-way, 8 for the three-way term.
eff_terms <- c("fmt", "col", "row", "fmt:col", "fmt:row", "col:row", "fmt:col:row")
est <- coef(fit)[eff_terms]
ci <- confint(fit)[eff_terms, ]
k <- lengths(regmatches(eff_terms, gregexpr(":", eff_terms))) + 1

effects <- data.frame(term = eff_terms,
                      ratio = exp(2^k * est),
                      lower = exp(2^k * ci[, 1]),
                      upper = exp(2^k * ci[, 2]))
effects$label <- c("Format (Parquet vs CSV)", "Columns (all vs two)",
                   "Rows (1M vs 100K)", "Format x Columns", "Format x Rows",
                   "Columns x Rows", "Three-way")
effects$order <- c(1, 3, 2, 4, 5, 6, 7)   # display order for the dashboard
print(effects, row.names = FALSE, digits = 3)

# Block effect and the other ANOVA terms
print(anova(fit))

# Residual plots
png("figures/residual_checks.png", width = 1600, height = 800, res = 150)
par(mfrow = c(1, 2)); plot(fit, which = 1:2)
dev.off()

# Geometric mean time and 95% CI for each of the 8 conditions (n = 5 each)
g <- do.call(rbind, lapply(split(tm, list(tm$format, tm$columns, tm$rows)), function(d) {
  x <- log(d$seconds); m <- mean(x); h <- qt(0.975, 4) * sd(x) / sqrt(5)
  data.frame(format = d$format[1], columns = d$columns[1], rows = d$rows[1],
             geo_mean_seconds = exp(m), lower = exp(m - h), upper = exp(m + h))
}))
rownames(g) <- NULL
print(g, row.names = FALSE, digits = 3)

# Spread of log time within each condition (checks equal-variance assumption)
spread <- aggregate(log(seconds) ~ format + columns + rows, data = tm, FUN = sd)
print(spread)

# Bootstrap check: resample 5 runs within each condition, 5000 times
cell <- unique(tm[, c("fmt", "col", "row")])
idx <- lapply(seq_len(nrow(cell)), function(i)
  which(tm$fmt == cell$fmt[i] & tm$col == cell$col[i] & tm$row == cell$row[i]))
f <- cell$fmt; cl <- cell$col; r <- cell$row
contr <- cbind(f, cl, r, f * cl, f * r, cl * r, f * cl * r)
kb <- c(1, 1, 1, 2, 2, 2, 3)
lt <- log(tm$seconds)

# The observed contrasts must reproduce the model ratios
obs <- exp(2^kb / 8 * colSums(contr * sapply(idx, function(i) mean(lt[i]))))
stopifnot(isTRUE(all.equal(unname(obs), unname(effects$ratio), tolerance = 1e-8)))

set.seed(2026)
boot <- replicate(5000, {
  m <- sapply(idx, function(i) mean(sample(lt[i], 5, replace = TRUE)))
  exp(2^kb / 8 * colSums(contr * m))
})
bci <- t(apply(boot, 1, quantile, probs = c(0.025, 0.975)))
compare <- data.frame(term = effects$term, ratio = effects$ratio,
                      model_lower = effects$lower, model_upper = effects$upper,
                      boot_lower = bci[, 1], boot_upper = bci[, 2])
print(compare, row.names = FALSE, digits = 3)

# Save results for the dashboard
write.csv(effects, "results/effects.csv", row.names = FALSE)
write.csv(g, "results/condition_times.csv", row.names = FALSE)
write.csv(compare, "results/effects_bootstrap.csv", row.names = FALSE)

writeLines(capture.output(sessionInfo()), "results/session_info.txt")
message("Analysis complete. Results saved in results/.")