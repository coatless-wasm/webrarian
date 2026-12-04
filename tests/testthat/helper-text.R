# A whole text file as one string.
read_text <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

# A path in the package's source tree, two levels above the tests.
repo_path <- function(...) test_path("..", "..", ...)
