# Create the randomized run order for the 2x2x2 factorial experiment
design <- expand.grid(format = c("csv", "parquet"),
                      columns = c("two", "all"),
                      rows = c(100000L, 1000000L),
                      stringsAsFactors = FALSE)

set.seed(2026)
runs <- do.call(rbind, lapply(1:5, function(b) {
  d <- design[sample(nrow(design)), ]
  d$block <- b
  d
}))
runs$run <- seq_len(nrow(runs))

dir.create("design", showWarnings = FALSE)
write.csv(runs, "design/run_order.csv", row.names = FALSE)