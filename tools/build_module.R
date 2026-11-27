# tools/build_module.R

src <- "R/modelterms.R"
dst <- "module/modelterms.R"
lines <- readLines(src, encoding = "UTF-8")

# 1. @name modelterms -->> @noRd
lines <- sub("^#' @name modelterms$", "#' @noRd", lines)

# 2. remove @rdname & @export
lines <- lines[!grepl("^#' @(rdname modelterms|export)$", lines)]

# 3. add header info
header <- c(
  "# Generated from R/modelterms.R -- do not edit by hand",
  ""
)

dir.create(dirname(dst), showWarnings = FALSE, recursive = TRUE)
writeLines(c(header, lines), dst, useBytes = TRUE)
message("Updated: ", dst)
