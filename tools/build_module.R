# tools/build_module.R
# Convert modelterms package R/ files into internal module file(s)

src <- "R/modelterms.R"
dst <- "module/modelterms-module.R"

lines <- readLines(src, encoding = "UTF-8")

# 1. @name modelterms -->> @noRd
lines <- sub("^#' @name modelterms$", "#' @noRd", lines)

# 2. remove @rdname & @export
lines <- lines[!grepl("^#' @(rdname modelterms|export)$", lines)]

# 3. add header info
header <- c(
  "# Generated from modelterms package -- do not edit by hand",
  "# Source: https://github.com/ryo-asashi/modelterms",
  ""
)

out_dir <- dirname(dst)
if (!dir.exists(out_dir)) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
}

writeLines(c(header, lines), dst, useBytes = TRUE)
message("Updated: ", dst)
