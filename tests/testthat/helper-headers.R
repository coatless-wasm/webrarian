# Parse a _headers file into a named list: pattern -> named character vector of
# headers. Mirrors the hosts' own format (a path line in column 0, indented
# `Name: value` lines beneath it, `#` comments and blanks ignored).
parse_headers_file <- function(path) {
  lines <- readLines(path, warn = FALSE)
  lines <- lines[!grepl("^\\s*#", lines) & nzchar(trimws(lines))]

  rules <- list()
  current <- NULL
  for (line in lines) {
    if (!grepl("^\\s", line)) {
      current <- trimws(line)
      rules[[current]] <- character()
    } else {
      expect_false(is.null(current), info = "header line before any path line")
      kv <- sub("^\\s+", "", line)
      name <- sub(":.*$", "", kv)
      value <- trimws(sub("^[^:]+:", "", kv))
      rules[[current]][[name]] <- value
    }
  }
  rules
}
