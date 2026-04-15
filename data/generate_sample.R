# Generate a sample QS dataset containing Japanese text, used for testing the
# app. Run once:
#   "C:/Program Files/R/R-4.5.3/bin/Rscript.exe" data/generate_sample.R
# Writes data/qs_sample.xpt.

options(encoding = "UTF-8")
library(haven)

qs <- data.frame(
  STUDYID  = rep("STUDY001", 10),
  USUBJID  = sprintf("STUDY001-%03d", c(1, 1, 1, 2, 2, 2, 3, 3, 3, 4)),
  QSSEQ    = c(1, 2, 3, 1, 2, 3, 1, 2, 3, 1),
  QSTESTCD = c("\u8cea\u554f1", "\u8cea\u554f2", "\u8cea\u554f3",
               "\u8cea\u554f1", "\u8cea\u554f2", "\u8cea\u554f3",
               "\u8cea\u554f1", "\u8cea\u554f2", "\u8cea\u554f3",
               "\u8cea\u554f1"),
  QSTEST   = c("\u4f53\u8abf\u306f\u3044\u304b\u304c\u3067\u3059\u304b",
               "\u75db\u307f\u306f\u3042\u308a\u307e\u3059\u304b",
               "\u7761\u773c\u306e\u8cea\u306f\u3069\u3046\u3067\u3059\u304b",
               "\u4f53\u8abf\u306f\u3044\u304b\u304c\u3067\u3059\u304b",
               "\u75db\u307f\u306f\u3042\u308a\u307e\u3059\u304b",
               "\u7761\u773c\u306e\u8cea\u306f\u3069\u3046\u3067\u3059\u304b",
               "\u4f53\u8abf\u306f\u3044\u304b\u304c\u3067\u3059\u304b",
               "\u75db\u307f\u306f\u3042\u308a\u307e\u3059\u304b",
               "\u7761\u773c\u306e\u8cea\u306f\u3069\u3046\u3067\u3059\u304b",
               "\u4f53\u8abf\u306f\u3044\u304b\u304c\u3067\u3059\u304b"),
  QSORRES  = c("\u826f\u3044", "\u306a\u3057", "\u3088\u304f\u7720\u308c\u305f",
               "\u666e\u901a", "\u5c11\u3057\u3042\u308a", "\u3042\u307e\u308a\u7720\u308c\u306a\u3044",
               "\u60aa\u3044", "\u5f37\u3044\u75db\u307f", "\u4e0d\u7720",
               NA),
  QSSTRESC = c("2", "0", "3", "1", "1", "2", "0", "3", "3", NA),
  QSDTC    = c("2026-01-05", "2026-01-05", "2026-01-05",
               "2026-01-06", "2026-01-06", "2026-01-06",
               "2026-01-07", "2026-01-07", "2026-01-07",
               "2026-01-08"),
  VISIT    = rep(c("\u30d9\u30fc\u30b9\u30e9\u30a4\u30f3", "\u7b2c1\u56de\u8a2a\u554f",
                   "\u7b2c2\u56de\u8a2a\u554f"), length.out = 10),
  COMMENT  = c("", "\u7279\u8a18\u4e8b\u9805\u306a\u3057", "",
               "\u8efd\u5fae\u306a\u4e0d\u5feb\u611f", "",
               "\u6539\u5584\u50be\u5411", "", "",
               "\u7d99\u7d9a\u89b3\u5bdf", ""),
  stringsAsFactors = FALSE
)

out_dir <- "data"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
haven::write_xpt(qs, file.path(out_dir, "qs_sample.xpt"))
cat("Wrote", file.path(out_dir, "qs_sample.xpt"), "\n")

# ---- AE sample (Japanese verbatim AETERM) -----------------------------------
# Typical SDTM AE dataset: the investigator records the verbatim term in the
# local language (Japanese) while AEDECOD is the MedDRA English preferred term.
ae <- data.frame(
  STUDYID  = rep("STUDY001", 8),
  USUBJID  = sprintf("STUDY001-%03d",
                     c(1, 1, 2, 2, 3, 3, 4, 4)),
  AESEQ    = c(1, 2, 1, 2, 1, 2, 1, 2),
  AETERM   = c("\u982d\u75db",                           # headache
               "\u306f\u304d\u6c17",                    # nausea
               "\u3081\u307e\u3044",                    # dizziness
               "\u982d\u75db",                           # headache (dup)
               "\u767a\u75b9",                           # rash
               "\u75b2\u52b4\u611f",                    # fatigue
               "\u982d\u75db",                           # headache (dup)
               "\u4e0b\u75e2"),                          # diarrhea
  AEDECOD  = c("Headache", "Nausea", "Dizziness", "Headache",
               "Rash", "Fatigue", "Headache", "Diarrhoea"),
  AEBODSYS = c("Nervous system disorders",
               "Gastrointestinal disorders",
               "Nervous system disorders",
               "Nervous system disorders",
               "Skin and subcutaneous tissue disorders",
               "General disorders",
               "Nervous system disorders",
               "Gastrointestinal disorders"),
  AESTDTC  = c("2026-01-06", "2026-01-07", "2026-01-05", "2026-01-09",
               "2026-01-08", "2026-01-10", "2026-01-11", "2026-01-12"),
  AEENDTC  = c("2026-01-07", "2026-01-08", "2026-01-06", "2026-01-10",
               "2026-01-11", "",           "2026-01-12", "2026-01-13"),
  AESEV    = c("MILD", "MODERATE", "MILD", "MODERATE",
               "MILD", "MILD", "MILD", "SEVERE"),
  AESER    = c("N", "N", "N", "N", "N", "N", "N", "Y"),
  AEREL    = c("NOT RELATED", "POSSIBLE", "NOT RELATED", "POSSIBLE",
               "RELATED", "NOT RELATED", "NOT RELATED", "POSSIBLE"),
  AEOUT    = c("\u56de\u5fa9",        # recovered
               "\u56de\u5fa9",
               "\u56de\u5fa9",
               "\u56de\u5fa9",
               "\u56de\u5fa9\u4e2d",  # recovering
               "\u4e0d\u660e",        # unknown
               "\u56de\u5fa9",
               "\u56de\u5fa9\u4e2d"),
  stringsAsFactors = FALSE
)
haven::write_xpt(ae, file.path(out_dir, "ae_sample.xpt"))
cat("Wrote", file.path(out_dir, "ae_sample.xpt"), "\n")
