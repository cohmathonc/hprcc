# Turn a saved covr coverage object into the CI coverage report and badge.
#
#   Rscript .github/scripts/coverage-report.R <coverage.rds> <out-dir>
#
# Writes to <out-dir>:
#   summary.md     total plus the per-file table; CI appends it to the job summary
#   coverage.json  shields.io endpoint JSON (what a public repo's README reads)
#   coverage.svg   a self-contained badge (what a private repo's README reads,
#                  since shields.io cannot fetch from a private repo)
#
# The script only reports. CI runs it after covr::package_coverage() has
# succeeded, so a failing test fails the job there, and a problem here never
# does. Needs only base R and covr. The same file is kept in hprcc and
# haemProcessR; change both.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("usage: coverage-report.R <coverage.rds> <out-dir>", call. = FALSE)
}
cov <- readRDS(args[[1]])
out_dir <- args[[2]]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Badge colour thresholds, on the floored percentage: the first row whose `min`
# the coverage reaches. The workflows repeat this table in a comment; keep the
# two in step. Hex values are shields.io's named colours.
thresholds <- data.frame(
  min = c(90, 80, 70, 60, 50, 0),
  name = c("brightgreen", "green", "yellowgreen", "yellow", "orange", "red"),
  hex = c("#4c1", "#97ca00", "#a4a61d", "#dfb317", "#fe7d37", "#e05d44")
)

# Per-file counts come from the same line tally covr::percent_coverage() uses,
# so the table adds up to the total.
lines <- covr::tally_coverage(cov, by = "line")
if (nrow(lines) == 0L) stop("coverage object has no lines", call. = FALSE)
hit <- lines$value > 0
files <- data.frame(
  file = sort(unique(lines$filename)),
  stringsAsFactors = FALSE
)
files$lines <- as.integer(tapply(hit, lines$filename, length)[files$file])
files$covered <- as.integer(tapply(hit, lines$filename, sum)[files$file])
files$pct <- 100 * files$covered / files$lines
files <- files[order(files$pct, files$file), ]

total <- covr::percent_coverage(cov, by = "line")
stopifnot(isTRUE(all.equal(total, 100 * sum(files$covered) / sum(files$lines))))

# --- summary.md -------------------------------------------------------------
fmt_pct <- function(x) sprintf("%.1f%%", x)
fmt_int <- function(x) format(x, big.mark = ",", trim = TRUE)
summary_md <- c(
  sprintf("## Test coverage: %s", fmt_pct(total)),
  "",
  sprintf(
    "%s of %s lines covered, in %d files. The line-by-line HTML report is the `coverage-report` artifact.",
    fmt_int(sum(files$covered)), fmt_int(sum(files$lines)), nrow(files)
  ),
  "",
  "<details><summary>Coverage by file, lowest first</summary>",
  "",
  "| File | Lines | Covered | Coverage |",
  "|:-----|------:|--------:|---------:|",
  sprintf(
    "| `%s` | %s | %s | %s |",
    files$file, fmt_int(files$lines), fmt_int(files$covered), fmt_pct(files$pct)
  ),
  "",
  "</details>"
)
writeLines(summary_md, file.path(out_dir, "summary.md"))

# --- badge ------------------------------------------------------------------
# Floored, so the badge never claims more than was measured.
pct <- floor(total)
colour <- thresholds[which(pct >= thresholds$min)[1], ]
label <- "coverage"
value <- sprintf("%d%%", as.integer(pct))

writeLines(
  sprintf(
    '{"schemaVersion":1,"label":"%s","message":"%s","color":"%s"}',
    label, value, colour$name
  ),
  file.path(out_dir, "coverage.json")
)

# Flat badge in the shields.io layout. Widths approximate Verdana 11px:
# "coverage" is 61px wide; digits are 7px, "%" 12px, plus 10px of padding.
label_w <- 61L
message_w <- 7L * (nchar(value) - 1L) + 12L + 10L
width <- label_w + message_w
svg <- c(
  sprintf(
    '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="20" role="img" aria-label="%s: %s">',
    width, label, value
  ),
  sprintf("<title>%s: %s</title>", label, value),
  '<linearGradient id="s" x2="0" y2="100%"><stop offset="0" stop-color="#bbb" stop-opacity=".1"/><stop offset="1" stop-opacity=".1"/></linearGradient>',
  sprintf('<clipPath id="r"><rect width="%d" height="20" rx="3" fill="#fff"/></clipPath>', width),
  sprintf(
    '<g clip-path="url(#r)"><rect width="%d" height="20" fill="#555"/><rect x="%d" width="%d" height="20" fill="%s"/><rect width="%d" height="20" fill="url(#s)"/></g>',
    label_w, label_w, message_w, colour$hex, width
  ),
  '<g fill="#fff" text-anchor="middle" font-family="Verdana,Geneva,DejaVu Sans,sans-serif" font-size="11">',
  sprintf(
    '<text x="%.1f" y="15" fill="#010101" fill-opacity=".3">%s</text><text x="%.1f" y="14">%s</text>',
    label_w / 2, label, label_w / 2, label
  ),
  sprintf(
    '<text x="%.1f" y="15" fill="#010101" fill-opacity=".3">%s</text><text x="%.1f" y="14">%s</text>',
    label_w + message_w / 2, value, label_w + message_w / 2, value
  ),
  "</g>",
  "</svg>"
)
writeLines(svg, file.path(out_dir, "coverage.svg"))

cat(sprintf("Test coverage: %s (badge %s, %s)\n", fmt_pct(total), value, colour$name))
