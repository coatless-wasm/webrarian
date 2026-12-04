# One measured size table (vignettes/getting-started.qmd, "Site size"),
# produced by tools/measure-sizes.R.

size_table <- function() {
  lines <- readLines(
    repo_path("vignettes", "getting-started.qmd"),
    warn = FALSE,
    encoding = "UTF-8"
  )
  rows <- grep("^\\| (Bare REPL|dplyr and ggplot2) \\|", lines, value = TRUE)
  if (length(rows) == 0L) {
    return(data.frame(
      site = character(),
      mode = character(),
      total = character(),
      engine = character(),
      packages = character(),
      viewer = character()
    ))
  }
  cells <- do.call(rbind, lapply(strsplit(rows, "|", fixed = TRUE), function(x) trimws(x[2:7])))
  colnames(cells) <- c("site", "mode", "total", "engine", "packages", "viewer")
  as.data.frame(cells, stringsAsFactors = FALSE)
}

# A size as bind() prints it ("0", "11.7K", "1.39M", "45.1M"), in M.
megabytes <- function(x) {
  if (identical(x, "0")) {
    return(0)
  }
  value <- as.numeric(sub("[KMG]$", "", x))
  switch(sub("^[0-9.]+", "", x), K = value / 1024, M = value, G = value * 1024)
}

test_that("the size table covers both engine modes and an included repo/, and adds up", {
  skip_if_no_source_tree()
  sizes <- size_table()
  expect_identical(nrow(sizes), 5L)
  expect_setequal(
    sizes$mode,
    c("engine bundled (default)", "engine from CDN", "engine bundled, with `repo/`")
  )
  for (i in seq_len(nrow(sizes))) {
    parts <- vapply(unlist(sizes[i, c("engine", "packages", "viewer")]), megabytes, numeric(1))
    # bind() rounds each figure to three significant digits, so the parts can
    # miss the total by up to about 0.15M (84M against 45.1M + 37.5M + 1.39M);
    # a gap of 0.2M or more is a row that does not add up.
    expect_lt(
      abs(sum(parts) - megabytes(sizes$total[[i]])),
      0.2,
      label = sprintf(
        "the gap between the parts and the total of '%s | %s'",
        sizes$site[[i]],
        sizes$mode[[i]]
      )
    )
  }
  # build.bundle-engine: false leaves the engine and the prebuilt packages to
  # webR's servers, as the article says.
  expect_true(all(sizes$engine[sizes$mode == "engine from CDN"] == "0"))
  expect_true(all(sizes$packages[sizes$mode == "engine from CDN"] == "0"))
  # build.package-repo: true includes repo/ beside the image: the same packages
  # twice, so its packages are the default row's doubled, to the rounding.
  dplyr <- sizes[sizes$site == "dplyr and ggplot2", ]
  image_only <- megabytes(dplyr$packages[dplyr$mode == "engine bundled (default)"])
  with_repo <- megabytes(dplyr$packages[dplyr$mode == "engine bundled, with `repo/`"])
  expect_lt(abs(with_repo - 2 * image_only), 1)
  expect_identical(
    dplyr$engine[dplyr$mode == "engine bundled, with `repo/`"],
    dplyr$engine[dplyr$mode == "engine bundled (default)"]
  )
})

# The build output quoted in "Build the site" is the same dplyr and ggplot2 site
# as the table's default row, so its sizes are the table's.
test_that("the quoted bind() output matches the size table", {
  skip_if_no_source_tree()
  sizes <- size_table()
  row <- sizes[sizes$site == "dplyr and ggplot2" & sizes$mode == "engine bundled (default)", ]
  lines <- readLines(
    repo_path("vignettes", "getting-started.qmd"),
    warn = FALSE,
    encoding = "UTF-8"
  )
  out <- grep("^Build complete! Output size: ", lines, value = TRUE)
  expect_length(out, 1L)
  expect_match(out, sprintf("Output size: %s (", row$total), fixed = TRUE)
  expect_match(out, sprintf("engine %s,", row$engine), fixed = TRUE)
  expect_match(out, sprintf("packages %s,", row$packages), fixed = TRUE)
  expect_match(out, sprintf("viewer %s)", row$viewer), fixed = TRUE)
})
