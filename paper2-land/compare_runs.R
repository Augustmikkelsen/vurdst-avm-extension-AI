# ------------------------------------------------------------------------------
# Compare the tables of two Paper 2 runs
# ------------------------------------------------------------------------------
#
#   Rscript paper2-land/compare_runs.R <old folder> <new folder> [report folder] [--strict]
#
# With --strict the script exits with status 1 when any table is different,
# has a different shape, or is in one run only, so that a pipeline can stop.
#
# Compares every csv table that is in both folders, for example a frozen run
# (output/paper2/frozen/<name>) with a rerun from an empty cache
# (output/paper2/saved_files_v3). Tables are compared cell by cell in the order
# they were written. Writes two files to the report folder (default: the new
# folder):
#
#   compare_summary.csv  one row per table: identical, equal within tolerance,
#                        different, different shape, or in one run only; the
#                        number of cells that differ and the largest absolute
#                        and relative difference
#   compare_cells.csv    the cells that differ (at most 200 per table)
#
# Numbers count as equal within tolerance when they differ by less than 1e-6
# relative to their size; the report still gives the largest difference.

args <- commandArgs(trailingOnly = TRUE)
strict <- "--strict" %in% args
args <- setdiff(args, "--strict")
if (length(args) < 2) stop("Usage: Rscript paper2-land/compare_runs.R <old folder> <new folder> [report folder]")
old_dir <- args[1]; new_dir <- args[2]
report_dir <- if (length(args) >= 3) args[3] else new_dir
for (d in c(old_dir, new_dir)) if (!dir.exists(d)) stop("No folder ", d)
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)

tolerance <- 1e-6
report_files <- c("compare_summary.csv", "compare_cells.csv")
tables <- function(d) setdiff(list.files(d, pattern = "[.]csv$"), report_files)
old_tables <- tables(old_dir); new_tables <- tables(new_dir)

read <- function(path) utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)

compare_table <- function(name) {
  row <- data.frame(table = name, status = NA_character_, rows_old = NA_integer_, rows_new = NA_integer_,
                    cells_different = NA_integer_, max_abs_difference = NA_real_, max_rel_difference = NA_real_)
  if (!name %in% new_tables) { row$status <- "old run only"; return(list(summary = row)) }
  if (!name %in% old_tables) { row$status <- "new run only"; return(list(summary = row)) }
  a <- read(file.path(old_dir, name)); b <- read(file.path(new_dir, name))
  row$rows_old <- nrow(a); row$rows_new <- nrow(b)
  if (!identical(dim(a), dim(b)) || !identical(names(a), names(b))) {
    row$status <- "different shape"
    return(list(summary = row))
  }
  cells <- list(); max_abs <- 0; max_rel <- 0; n_diff <- 0; exact <- TRUE
  for (v in names(a)) {
    x <- a[[v]]; y <- b[[v]]
    if (is.numeric(x) && is.numeric(y)) {
      both_na <- is.na(x) & is.na(y)
      one_na <- xor(is.na(x), is.na(y))
      abs_diff <- abs(x - y); abs_diff[both_na] <- 0
      rel_diff <- abs_diff / pmax(abs(x), abs(y), 1e-12); rel_diff[both_na] <- 0
      if (any(abs_diff[!one_na] > 0) || any(one_na)) exact <- FALSE
      differs <- one_na | (!is.na(rel_diff) & rel_diff > tolerance)
      if (any(!one_na)) {
        max_abs <- max(max_abs, abs_diff[!one_na], na.rm = TRUE)
        max_rel <- max(max_rel, rel_diff[!one_na], na.rm = TRUE)
      }
    } else {
      differs <- as.character(x) != as.character(y)
      differs[is.na(differs)] <- xor(is.na(x), is.na(y))[is.na(differs)]
      if (any(differs)) exact <- FALSE
    }
    if (any(differs)) {
      i <- which(differs)
      n_diff <- n_diff + length(i)
      cells[[v]] <- data.frame(table = name, row = i, column = v, old = as.character(x[i]), new = as.character(y[i]))
    }
  }
  row$cells_different <- n_diff
  row$max_abs_difference <- max_abs
  row$max_rel_difference <- max_rel
  row$status <- if (exact) "identical" else if (n_diff == 0) "equal within tolerance" else "different"
  cells <- do.call(rbind, cells)
  if (!is.null(cells)) cells <- utils::head(cells, 200)
  list(summary = row, cells = cells)
}

results <- lapply(sort(union(old_tables, new_tables)), compare_table)
summary <- do.call(rbind, lapply(results, `[[`, "summary"))
cells <- do.call(rbind, lapply(results, `[[`, "cells"))
if (is.null(cells)) cells <- data.frame(table = character(), row = integer(), column = character(), old = character(), new = character())
utils::write.csv(summary, file.path(report_dir, "compare_summary.csv"), row.names = FALSE)
utils::write.csv(cells, file.path(report_dir, "compare_cells.csv"), row.names = FALSE)

cat(sprintf("%d tables: %s\n", nrow(summary),
            paste(sprintf("%d %s", as.integer(table(summary$status)), names(table(summary$status))), collapse = ", ")))
moved <- summary[summary$status %in% c("different", "different shape"), ]
if (nrow(moved) > 0) print(moved[, c("table", "status", "cells_different", "max_rel_difference")], row.names = FALSE)
cat("Report written to", normalizePath(report_dir), "\n")
if (strict && any(summary$status %in% c("different", "different shape", "old run only", "new run only"))) quit(save = "no", status = 1)
