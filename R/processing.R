# Processing helpers for PMDA eCTD Japanese-text handler.

# Unicode ranges covering Hiragana, Katakana, CJK Unified Ideographs,
# and Halfwidth/Fullwidth forms used in Japanese text.
JP_REGEX <- "[\u3040-\u309F\u30A0-\u30FF\u4E00-\u9FFF\uFF00-\uFFEF]"

PLACEHOLDER <- "the Japanese text is provided in source dataset"

contains_japanese <- function(x) {
  if (!is.character(x)) return(FALSE)
  any(grepl(JP_REGEX, x, perl = TRUE), na.rm = TRUE)
}

detect_japanese_columns <- function(df) {
  names(df)[vapply(df, contains_japanese, logical(1))]
}

read_dataset <- function(path) {
  ext <- tolower(tools::file_ext(path))
  switch(ext,
    sas7bdat = haven::read_sas(path),
    xpt      = haven::read_xpt(path),
    csv      = readr::read_csv(path,
                               locale = readr::locale(encoding = "UTF-8"),
                               show_col_types = FALSE),
    stop("Unsupported file extension: .", ext)
  )
}

write_dataset <- function(df, path) {
  ext <- tolower(tools::file_ext(path))
  switch(ext,
    sas7bdat = haven::write_sas(df, path),
    xpt      = haven::write_xpt(df, path),
    csv      = readr::write_csv(df, path),
    stop("Unsupported file extension: .", ext)
  )
}

# Domain code from filename, e.g. "qs.xpt" -> "QS", "adqs.sas7bdat" -> "ADQS".
domain_from_name <- function(filename) {
  toupper(tools::file_path_sans_ext(basename(filename)))
}

# Classify upload as SDTM or ADaM. ADaM datasets conventionally start with "AD".
infer_class <- function(filename) {
  base <- tools::file_path_sans_ext(basename(filename))
  if (grepl("^ad", base, ignore.case = TRUE)) "adam" else "sdtm"
}

# Build placeholder version of `df` by replacing Japanese values in `jp_cols`.
#
# Column-name rules (case-insensitive):
#   - <xx>TESTCD : unique sequential codes per distinct original value,
#                  e.g. QSTEST1, QSTEST2, ...  (prefix = TESTCD without "CD").
#   - <xx>TEST   : numbered placeholder aligned to TESTCD index when present,
#                  e.g. "the Japanese text is provided in source dataset 01".
#                  If no TESTCD column is selected, numbering is by unique TEST value.
#   - everything else : replaced with the plain placeholder string.
#
# NA and empty strings are preserved.
replace_japanese <- function(df, jp_cols) {
  if (length(jp_cols) == 0) return(df)

  is_testcd <- grepl("TESTCD$", jp_cols, ignore.case = TRUE)
  is_test   <- grepl("TEST$",   jp_cols, ignore.case = TRUE) & !is_testcd

  testcd_cols <- jp_cols[is_testcd]
  test_cols   <- jp_cols[is_test]
  other_cols  <- setdiff(jp_cols, c(testcd_cols, test_cols))

  df_new <- df

  # Pair each TESTCD column with a matching TEST column (e.g. QSTESTCD <-> QSTEST).
  paired_test <- character(0)
  for (cd_col in testcd_cols) {
    prefix <- sub("CD$", "", toupper(cd_col))  # "QSTESTCD" -> "QSTEST"
    orig_cd <- as.character(df[[cd_col]])
    nonblank <- !is.na(orig_cd) & nzchar(orig_cd)
    unique_cds <- unique(orig_cd[nonblank])
    cd_idx <- setNames(seq_along(unique_cds), unique_cds)

    new_cd <- orig_cd
    new_cd[nonblank] <- paste0(prefix, cd_idx[orig_cd[nonblank]])
    df_new[[cd_col]] <- new_cd

    # Find a TEST column in the same domain (same prefix).
    match_test <- test_cols[toupper(test_cols) == prefix]
    if (length(match_test) == 1) {
      paired_test <- c(paired_test, match_test)
      orig_test <- as.character(df[[match_test]])
      nb_test <- !is.na(orig_test) & nzchar(orig_test)
      # Align numbering to TESTCD index via row position.
      new_test <- orig_test
      new_test[nb_test] <- sprintf("%s %02d", PLACEHOLDER, cd_idx[orig_cd[nb_test]])
      df_new[[match_test]] <- new_test
    }
  }

  # TEST columns with no paired TESTCD: number by unique TEST value.
  lone_test <- setdiff(test_cols, paired_test)
  for (t_col in lone_test) {
    orig <- as.character(df[[t_col]])
    nb <- !is.na(orig) & nzchar(orig)
    unique_vals <- unique(orig[nb])
    idx <- setNames(seq_along(unique_vals), unique_vals)
    new_val <- orig
    new_val[nb] <- sprintf("%s %02d", PLACEHOLDER, idx[orig[nb]])
    df_new[[t_col]] <- new_val
  }

  # Generic columns: plain placeholder for any non-empty cell that contains Japanese.
  for (col in other_cols) {
    orig <- as.character(df[[col]])
    has_jp <- !is.na(orig) & nzchar(orig) & grepl(JP_REGEX, orig, perl = TRUE)
    new_val <- orig
    new_val[has_jp] <- PLACEHOLDER
    df_new[[col]] <- new_val
  }

  df_new
}

# Per-column Japanese content summary for one dataset.
# Returns a data.frame with one row per character column that contains JP text.
summarize_japanese <- function(df) {
  out <- data.frame(column = character(0),
                    rows_with_jp = integer(0),
                    unique_jp_values = integer(0),
                    stringsAsFactors = FALSE)
  for (col in names(df)[vapply(df, is.character, logical(1))]) {
    x <- as.character(df[[col]])
    has_jp <- !is.na(x) & grepl(JP_REGEX, x, perl = TRUE)
    n <- sum(has_jp)
    if (n == 0) next
    out <- rbind(out, data.frame(
      column = col,
      rows_with_jp = n,
      unique_jp_values = length(unique(x[has_jp])),
      stringsAsFactors = FALSE
    ))
  }
  out
}

# Build an auditing report for a single dataset.
# Arguments:
#   original    : original data.frame (Japanese intact)
#   placeholder : data.frame after replace_japanese()
#   jp_cols     : columns the user selected for replacement
# Returns a data.frame with one row per JP-containing column.
build_report <- function(original, placeholder, jp_cols,
                         dataset, class, domain) {
  summ <- summarize_japanese(original)
  if (nrow(summ) == 0) return(NULL)

  selected <- summ$column %in% jp_cols

  handling <- ifelse(
    !selected,
    "Not selected -- Japanese retained in both folders",
    vapply(summ$column, function(col) {
      if (grepl("TESTCD$", col, ignore.case = TRUE)) {
        sprintf("Sequential code (%sN) per unique Japanese value",
                sub("CD$", "", toupper(col)))
      } else if (grepl("TEST$", col, ignore.case = TRUE)) {
        "Numbered placeholder aligned to TESTCD index"
      } else {
        "Replaced with generic placeholder"
      }
    }, character(1))
  )

  example <- mapply(function(col, sel) {
    if (!sel) return("(not replaced)")
    o <- as.character(original[[col]])
    p <- as.character(placeholder[[col]])
    has_jp <- !is.na(o) & grepl(JP_REGEX, o, perl = TRUE)
    idx <- which(has_jp)
    if (length(idx) == 0) return("")
    idx <- idx[seq_len(min(2, length(idx)))]
    paste(sprintf('"%s" -> "%s"', o[idx], p[idx]), collapse = "  |  ")
  }, summ$column, selected, SIMPLIFY = TRUE, USE.NAMES = FALSE)

  data.frame(
    dataset          = dataset,
    class            = class,
    domain           = domain,
    column           = summ$column,
    rows_with_jp     = summ$rows_with_jp,
    unique_jp_values = summ$unique_jp_values,
    handling         = handling,
    example          = example,
    stringsAsFactors = FALSE
  )
}

# Row-level audit log for a single dataset.
# One record per actual change: dataset, row index, key identifiers,
# column, original value, replacement value, rule applied, timestamp, user.
# Intended for GxP / 21 CFR Part 11-style traceability.
build_row_audit <- function(original, placeholder, jp_cols,
                            dataset, class, domain,
                            timestamp = Sys.time(),
                            user      = Sys.info()[["user"]]) {
  if (length(jp_cols) == 0 || nrow(original) == 0) return(NULL)

  ts_str <- format(timestamp, "%Y-%m-%dT%H:%M:%S%z")

  # Identify a subject key and a sequence key if they exist.
  key_subj <- intersect(c("USUBJID", "SUBJID"), names(original))
  key_subj <- if (length(key_subj)) key_subj[1] else NA_character_
  seq_candidates <- grep("SEQ$", names(original),
                         ignore.case = TRUE, value = TRUE)
  key_seq <- if (length(seq_candidates)) seq_candidates[1] else NA_character_

  rule_for <- function(col) {
    if (grepl("TESTCD$", col, ignore.case = TRUE)) {
      sprintf("Sequential code (%sN) per unique Japanese value",
              sub("CD$", "", toupper(col)))
    } else if (grepl("TEST$", col, ignore.case = TRUE)) {
      "Numbered placeholder aligned to TESTCD index"
    } else {
      "Replaced with generic placeholder"
    }
  }

  chunks <- list()
  for (col in jp_cols) {
    o <- as.character(original[[col]])
    p <- as.character(placeholder[[col]])
    had_jp <- !is.na(o) & nzchar(o) & grepl(JP_REGEX, o, perl = TRUE)
    changed_here <- had_jp & (is.na(p) | o != p)
    idx <- which(changed_here)
    if (length(idx) == 0) next
    chunks[[col]] <- data.frame(
      timestamp         = ts_str,
      user              = user,
      dataset           = dataset,
      class             = class,
      domain            = domain,
      row               = idx,
      usubjid           = if (!is.na(key_subj)) as.character(original[[key_subj]])[idx] else NA_character_,
      seq               = if (!is.na(key_seq))  as.character(original[[key_seq]])[idx]  else NA_character_,
      column            = col,
      original_value    = o[idx],
      replacement_value = p[idx],
      rule              = rule_for(col),
      stringsAsFactors  = FALSE
    )
  }
  if (length(chunks) == 0) return(NULL)
  do.call(rbind, chunks)
}

# Build a plain-text session metadata block (goes next to the audit CSVs).
build_session_metadata <- function(files_summary,
                                   timestamp = Sys.time(),
                                   user      = Sys.info()[["user"]]) {
  sess <- sessionInfo()
  lines <- c(
    "PMDA eCTD Japanese Text Handler -- Audit Session Metadata",
    paste0("Generated : ", format(timestamp, "%Y-%m-%dT%H:%M:%S%z")),
    paste0("User      : ", user),
    paste0("R version : ", R.version.string),
    paste0("Platform  : ", sess$platform),
    paste0("Locale    : ", Sys.getlocale("LC_CTYPE")),
    "",
    "Files processed:"
  )
  if (length(files_summary) == 0) {
    lines <- c(lines, "  (none)")
  } else {
    for (f in files_summary) {
      lines <- c(lines,
        sprintf("  %s  class=%s  domain=%s  rows=%d  cols=%d  jp_cols_selected=%d",
                f$name, f$class, f$domain, f$rows, f$cols, f$jp_cols))
    }
  }
  paste(lines, collapse = "\n")
}

# Write one dataset pair (original + placeholder) under `root`.
# Returns the paths written.
write_pair <- function(original_df, placeholder_df, root, class, name_base, ext) {
  e_dir <- file.path(root, class)
  j_dir <- file.path(root, paste0(class, "_j"))
  dir.create(e_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(j_dir, recursive = TRUE, showWarnings = FALSE)

  e_path <- file.path(e_dir, paste0(name_base, ".", ext))
  j_path <- file.path(j_dir, paste0(name_base, ".", ext))
  write_dataset(placeholder_df, e_path)
  write_dataset(original_df, j_path)
  c(e_path, j_path)
}
