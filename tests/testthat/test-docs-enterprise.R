# The Enterprise Mirror article: a mirror, or a bind() site with
# build.package-repo, serves packages to sites on other origins. The page's
# requests to another origin need Access-Control-Allow-Origin on /repo/, which
# _headers carries (cache_rules()) and the article's server configurations
# must carry too.

enterprise_blocks <- function(lang) {
  Filter(
    function(b) identical(b$lang, lang),
    fenced_blocks(fs::path("vignettes", "enterprise.qmd"))
  )
}

test_that("the mirror's _headers opens /repo/ to other origins, as the article's configurations do", {
  skip_if_no_source_tree()
  rules <- cache_rules()
  rule <- rules[[match("/repo/*", vapply(rules, `[[`, character(1), "path"))]]
  expect_identical(unname(rule$headers["Access-Control-Allow-Origin"]), "*")

  nginx <- enterprise_blocks("nginx")
  expect_length(nginx, 1L)
  conf <- paste(nginx[[1]]$lines, collapse = "\n")
  # nginx drops the server's add_header lines in a location that adds its own,
  # so the /repo/ block repeats the isolation headers.
  repo_block <- regmatches(conf, regexpr("location /repo/ \\{[^}]*\\}", conf))
  expect_length(repo_block, 1L)
  for (h in c(
    'add_header Cross-Origin-Opener-Policy "same-origin" always;',
    'add_header Cross-Origin-Embedder-Policy "require-corp" always;',
    'add_header Cache-Control "no-cache" always;',
    'add_header Access-Control-Allow-Origin "*" always;'
  )) {
    expect_match(repo_block, h, fixed = TRUE, info = h)
  }

  apache <- paste(unlist(lapply(enterprise_blocks("apache"), `[[`, "lines")), collapse = "\n")
  expect_match(
    apache,
    '<Directory /srv/webr-mirror/repo>\\s+Header always set Access-Control-Allow-Origin "\\*"\\s+</Directory>'
  )
})

test_that("the article shows sites installing from a mirror and from a site's repo/", {
  skip_if_no_source_tree()
  text <- gsub(
    "\\s+",
    " ",
    paste(
      readLines(repo_path("vignettes", "enterprise.qmd"), warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
  )
  expect_match(text, "## Installing from the mirror in your sites", fixed = TRUE)
  expect_match(text, "](images/shared-repo.svg)", fixed = TRUE)
  yaml <- vapply(
    enterprise_blocks("yaml"),
    function(b) paste(b$lines, collapse = "\n"),
    character(1)
  )
  expect_true(
    any(grepl('repos:\n    - "https://webr.internal.example.com/repo"', yaml, fixed = TRUE)),
    info = "a packages.repos block naming the mirror"
  )
  expect_true(
    any(grepl("package-repo: true", yaml, fixed = TRUE)),
    info = "a build.package-repo block"
  )
  expect_false(grepl("the each", text, fixed = TRUE))
})

# Access-Control-Allow-Origin: * lets any page a visitor's browser opens read
# repo/, internet pages included, so internal packages need a named origin.
test_that("the article tells an intranet to name its origins for internal packages", {
  skip_if_no_source_tree()
  text <- gsub(
    "\\s+",
    " ",
    paste(
      readLines(repo_path("vignettes", "enterprise.qmd"), warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
  )
  expect_match(text, "including a page from the internet", fixed = TRUE)
  expect_match(text, "For a `repo/` that holds internal packages, name the origin", fixed = TRUE)
})

test_that("the bind()/mirror table says a site installs what it does not bundle", {
  skip_if_no_source_tree()
  lines <- readLines(repo_path("vignettes", "enterprise.qmd"), warn = FALSE, encoding = "UTF-8")
  row <- grep("^\\| Packages \\|", lines, value = TRUE)
  expect_length(row, 1L)
  expect_match(
    row,
    "| bundled in its library image, or installed when the page opens |",
    fixed = TRUE
  )
})

# The Ecosystem article quotes part of a built page's config: what a default
# build of a collection with two packages writes.
test_that("the ecosystem article's config shows a default build's package sources", {
  skip_if_no_source_tree()
  blocks <- Filter(
    function(b) identical(b$lang, "json"),
    fenced_blocks(fs::path("vignettes", "ecosystem.qmd"))
  )
  wire <- Filter(function(b) any(grepl('"library-images"', b$lines, fixed = TRUE)), blocks)
  expect_length(wire, 1L)
  pkgs <- jsonlite::fromJSON(
    paste(wire[[1]]$lines, collapse = "\n"),
    simplifyVector = FALSE
  )$packages
  r <- viewer_package_repos(offline = FALSE, has_local_repo = FALSE)
  expect_identical(pkgs[["repo-url"]], r$repo_url)
  expect_identical(as.character(unlist(pkgs$repos)), as.character(unlist(r$repos)))
})
