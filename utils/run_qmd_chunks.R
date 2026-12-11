# =====================================================================
# run_qmd_chunks.R — Execute active R chunks of a .qmd file in order
# Usage: Rscript --vanilla utils/run_qmd_chunks.R <qmd> [--skip lbl1,lbl2,...]
# =====================================================================
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L) stop("Usage: Rscript --vanilla utils/run_qmd_chunks.R <qmd> [--skip lbl1,lbl2]")
qmd <- args[1]
stopifnot(file.exists(qmd))

skip_labels <- character(0)
if (length(args) >= 3L && args[2] == "--skip") {
  skip_labels <- trimws(strsplit(args[3], ",", fixed = TRUE)[[1]])
}

# If skipping chunks, strip the body of matching chunks in a temp copy of .qmd
qmd_to_purl <- qmd
if (length(skip_labels) > 0L) {
  lines <- readLines(qmd, warn = FALSE)
  out_lines <- character(0)
  skipped_found <- character(0)
  i <- 1L
  n <- length(lines)
  while (i <= n) {
    if (grepl("^```\\{r", lines[i])) {
      # Collect full chunk
      j <- i + 1L
      while (j <= n && !grepl("^```\\s*$", lines[j])) j <- j + 1L
      chunk <- lines[i:min(j, n)]
      lbl_lines <- grep("^#\\|\\s*label:\\s*", chunk, value = TRUE)
      lbl <- if (length(lbl_lines) > 0L) trimws(sub("^#\\|\\s*label:\\s*", "", lbl_lines[1])) else ""
      if (nzchar(lbl) && lbl %in% skip_labels) {
        skipped_found <- c(skipped_found, lbl)
      } else {
        out_lines <- c(out_lines, chunk)
      }
      i <- j + 1L
    } else {
      out_lines <- c(out_lines, lines[i])
      i <- i + 1L
    }
  }
  tmp_qmd <- tempfile(fileext = ".qmd")
  writeLines(out_lines, tmp_qmd)
  on.exit(unlink(tmp_qmd), add = TRUE)
  qmd_to_purl <- tmp_qmd
  cat(sprintf("Skipped %d chunks: %s\n", length(skipped_found), paste(skipped_found, collapse = ", "))); flush.console()
}

tmp_r <- tempfile(fileext = ".R")
on.exit(unlink(tmp_r), add = TRUE)

cat(sprintf("=== Purling %s ===\n", qmd)); flush.console()
knitr::purl(qmd_to_purl, output = tmp_r, documentation = 0L, quiet = TRUE)

cat(sprintf("=== Executing %s ===\n", qmd)); flush.console()
t0 <- Sys.time()
env <- new.env(parent = globalenv())
source(tmp_r, local = env)
cat(sprintf("=== Finished %s in %.1f s ===\n", qmd, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
