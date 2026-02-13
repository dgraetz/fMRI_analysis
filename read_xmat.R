f <- "failed_glms/goodTRs/sub-GLACIER100/xmat_files/sub-GLACIER100_task-glacier_run-1_space-T1w_trlbeach9_nocensor_xmat.1D"   # <- change this

# read all lines
lines <- readLines(f)

# find first line that does NOT start with '#'
first_data_line <- which(!grepl("^\\s*#", lines))[1]
if (is.na(first_data_line)) stop("No numeric data found in file.")

# read numeric block from that line onward
dat <- read.table(text = lines[first_data_line:length(lines)], header = FALSE, stringsAsFactors = FALSE)

# try to extract ColumnLabels from header (if present)
lbl_line <- grep("^#\\s*ColumnLabels\\s*=\\s*\"", lines, value = TRUE)
if (length(lbl_line) >= 1) {
  # take first occurrence, strip leading '# ColumnLabels = "' and trailing '"'
  lbl <- sub('^#\\s*ColumnLabels\\s*=\\s*"', "", lbl_line[1])
  lbl <- sub('"\\s*$', "", lbl)
  # split on semicolon ; (labels appear separated by " ; ")
  cols <- strsplit(lbl, "\\s*;\\s*")[[1]]
  # If number of labels doesn't match columns, warn and adapt
  if (length(cols) == ncol(dat)) {
    colnames(dat) <- make.names(cols, unique = TRUE)
  } else {
    warning(sprintf("Parsed %d ColumnLabels but data has %d columns. Using default names.",
                    length(cols), ncol(dat)))
    # still attempt to use as many as possible
    nuse <- min(length(cols), ncol(dat))
    colnames(dat)[1:nuse] <- make.names(cols[1:nuse], unique = TRUE)
  }
} else {
  message("No ColumnLabels found in header — using default column names.")
}

# result as data.frame
df <- as.data.frame(dat)
rownames(df) <- NULL

# quick checks
print(dim(df))
print(head(df, 6))
