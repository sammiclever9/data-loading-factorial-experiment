library(DBI)
library(duckdb)

# Read the run order fixed before data collection
runs <- read.csv("design/run_order.csv", stringsAsFactors = FALSE)
dir.create("results", showWarnings = FALSE)
out <- "results/timings.csv"

# Skip runs already saved, so an interrupted session can resume
done <- if (file.exists(out)) read.csv(out)$run else integer(0)

# Load the data into R once and record the time
load_once <- function(format, columns, rows) {
  path <- sprintf("data/data_%d.%s", rows, format)
  src  <- if (format == "csv") sprintf("read_csv('%s')", path)
  else sprintf("read_parquet('%s')", path)
  cols <- if (columns == "two") "x1, n1" else "*"
  
  con <- dbConnect(duckdb::duckdb())
  on.exit(dbDisconnect(con, shutdown = TRUE))
  gc()
  t0 <- Sys.time()
  d <- dbGetQuery(con, sprintf("SELECT %s FROM %s", cols, src))
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  list(seconds = secs, n_rows = nrow(d), n_cols = ncol(d), sum_x1 = sum(d$x1))
}

for (i in seq_len(nrow(runs))) {
  r <- runs[i, ]
  if (r$run %in% done) next
  
  invisible(load_once(r$format, r$columns, r$rows))      # warm-up, not recorded
  res <- load_once(r$format, r$columns, r$rows)          # recorded run
  
  row <- data.frame(run = r$run, block = r$block, format = r$format,
                    columns = r$columns, rows = r$rows, seconds = res$seconds,
                    n_rows = res$n_rows, n_cols = res$n_cols,
                    sum_x1 = round(res$sum_x1, 6))
  write.table(row, out, sep = ",", row.names = FALSE,
              col.names = !file.exists(out), append = file.exists(out))
  message(sprintf("Run %d of %d: %s, %s columns, %d rows: %.3f s",
                  r$run, nrow(runs), r$format, r$columns, r$rows, res$seconds))
}
