library(DBI)
library(duckdb)

# Fixed seed so anyone can regenerate the same data
set.seed(20261218)
n <- 1000000L

# Build a 20-column table: id, 8 decimals, 6 integers, 5 text columns
df <- data.frame(id = seq_len(n))
for (j in 1:8) df[[paste0("x", j)]] <- round(rnorm(n), 4)
for (j in 1:6) df[[paste0("n", j)]] <- sample.int(1000L, n, replace = TRUE)
for (j in 1:5) df[[paste0("s", j)]] <- paste0("cat", sample.int(50L, n, replace = TRUE))
stopifnot(ncol(df) == 20, nrow(df) == n)

# Write both formats at both sizes (the small file is the first 100,000 rows)
dir.create("data", showWarnings = FALSE)
con <- dbConnect(duckdb::duckdb())
sizes <- c(100000L, 1000000L)

for (size in sizes) {
  duckdb_register(con, "tbl", df[seq_len(size), ])
  dbExecute(con, sprintf("COPY tbl TO 'data/data_%d.csv' (HEADER, DELIMITER ',')", size))
  dbExecute(con, sprintf("COPY tbl TO 'data/data_%d.parquet' (FORMAT PARQUET)", size))
  duckdb_unregister(con, "tbl")
}

# Check that each file reproduces the original table exactly
checks <- data.frame()
for (size in sizes) {
  duckdb_register(con, "orig", df[seq_len(size), ])
  for (fmt in c("csv", "parquet")) {
    path <- sprintf("data/data_%d.%s", size, fmt)
    src  <- if (fmt == "csv") sprintf("read_csv('%s')", path) else sprintf("read_parquet('%s')", path)
    
    # Rows in the original but not the file, and the reverse
    missing_rows <- dbGetQuery(con, sprintf(
      "SELECT count(*) FROM (SELECT * FROM orig EXCEPT ALL SELECT * FROM %s)", src))[[1]]
    extra_rows <- dbGetQuery(con, sprintf(
      "SELECT count(*) FROM (SELECT * FROM %s EXCEPT ALL SELECT * FROM orig)", src))[[1]]
    n_rows <- dbGetQuery(con, sprintf("SELECT count(*) FROM %s", src))[[1]]
    
    checks <- rbind(checks, data.frame(
      rows = size, format = fmt, file_rows = n_rows,
      missing = missing_rows, extra = extra_rows,
      size_mb = round(file.size(path) / 1024^2, 1)))
  }
  duckdb_unregister(con, "orig")
}
dbDisconnect(con, shutdown = TRUE)

print(checks)
stopifnot(all(checks$missing == 0), all(checks$extra == 0),
          all(checks$file_rows == checks$rows))
message("All four files match the original table.")
