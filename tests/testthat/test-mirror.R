# collection_mirror() against a local fixture repository.

skip_if_not_installed("httpuv")

# Sets up a mirror build against `repo`, a fixture repository standing in for repo.r-wasm.org,
# with a fake engine and an isolated cache. Returns a fresh path for the mirror.
local_mirror_out <- function(repo, env = parent.frame()) {
  local_fake_engine(env = env)
  local_isolated_cache(env = env)
  testthat::local_mocked_bindings(default_repo_url = function() repo$url, .env = env)
  fs::path(withr::local_tempdir(.local_envir = env), "mirror")
}

mirror_contrib <- function(out) fs::path(out, "repo", "bin", "emscripten", "contrib", "4.6")

test_that("a selective mirror bundles packages and dependencies, an index, _headers, the kill-switch sw.js, share-links off and offline", {
  repo <- local_fixture_repo(list(
    alpha = c(Version = "1.0", Imports = "beta"),
    beta = c(Version = "1.0")
  ))
  out <- local_mirror_out(repo)

  suppressMessages(collection_mirror(out, packages = "alpha", webr_version = "0.6.0"))

  expect_setequal(
    unname(read.dcf(fs::path(mirror_contrib(out), "PACKAGES"))[, "Package"]),
    c("alpha", "beta")
  )
  expect_true(fs::file_exists(fs::path(out, "_headers")))
  # A mirror is a package repository: pages on other origins may install from it.
  expect_identical(
    parse_headers_file(fs::path(out, "_headers"))[["/repo/*"]][["Access-Control-Allow-Origin"]],
    "*"
  )
  expect_true(fs::file_exists(fs::path(out, "webr", "v0.6.0", "R.wasm")))
  # A mirror has no service worker, so it includes the kill-switch one and
  # registers none.
  expect_match(
    read_text(fs::path(out, "sw.js")),
    "self.registration.unregister()",
    fixed = TRUE
  )
  expect_false(grepl(
    "serviceWorker",
    read_text(fs::path(out, "index.html")),
    fixed = TRUE
  ))
  cfg <- read_inline_viewer_config(read_text(fs::path(out, "index.html")))
  expect_equal(cfg[["share-links"]], "off")
  expect_equal(cfg[["engine-base-url"]], "./webr/v0.6.0/")
  # Always offline: its own ./repo and nothing else.
  expect_true(cfg$offline)
  expect_equal(cfg$packages[["repo-url"]], "./repo")
  expect_length(cfg$packages$repos, 0L)
})

test_that("a requested package that cannot be mirrored is an error, not a silent gap", {
  repo <- local_fixture_repo(
    list(alpha = c(Version = "1.0"), beta = c(Version = "1.0")),
    missing = "beta"
  )
  out <- local_mirror_out(repo)
  expect_error(
    suppressMessages(collection_mirror(out, packages = c("alpha", "beta"), webr_version = "0.6.0")),
    "beta"
  )
  expect_error(
    suppressMessages(collection_mirror(out, packages = "notapkg", webr_version = "0.6.0")),
    "notapkg"
  )
})

test_that("a corrupt download is rejected, and a verified one is kept on resume", {
  bad <- local_fixture_repo(list(alpha = c(Version = "1.0")), corrupt = "alpha")
  out <- local_mirror_out(bad)
  expect_error(
    suppressMessages(collection_mirror(out, packages = "alpha", webr_version = "0.6.0")),
    "checksum"
  )

  good <- local_fixture_repo(list(alpha = c(Version = "1.0")))
  local_mocked_bindings(default_repo_url = function() good$url)
  suppressMessages(collection_mirror(out, packages = "alpha", webr_version = "0.6.0"))
  msgs <- testthat::capture_messages(collection_mirror(
    out,
    packages = "alpha",
    webr_version = "0.6.0"
  ))
  expect_true(any(grepl("1 already present", msgs, fixed = TRUE)))
})

test_that("a full mirror covers every repository and indexes only the files it has", {
  a <- local_fixture_repo(
    list(pkga = c(Version = "1.0"), pkgb = c(Version = "1.0")),
    missing = "pkgb"
  )
  b <- local_fixture_repo(list(pkgc = c(Version = "1.0")))
  out <- local_mirror_out(a)

  expect_warning(
    suppressMessages(collection_mirror(out, mode = "full", repos = b$url, webr_version = "0.6.0")),
    "pkgb"
  )
  expect_setequal(
    unname(read.dcf(fs::path(mirror_contrib(out), "PACKAGES"))[, "Package"]),
    c("pkga", "pkgc")
  )
})

test_that("an empty mirror still has a (empty) package index", {
  repo <- local_fixture_repo(list())
  out <- local_mirror_out(repo)
  suppressMessages(collection_mirror(out, webr_version = "0.6.0"))
  expect_true(fs::file_exists(fs::path(mirror_contrib(out), "PACKAGES.rds")))
  expect_equal(nrow(readRDS(fs::path(mirror_contrib(out), "PACKAGES.rds"))), 0L)
})

test_that("mirror-config.json records a UTC timestamp", {
  repo <- local_fixture_repo(list())
  out <- local_mirror_out(repo)
  suppressMessages(collection_mirror(out, webr_version = "0.6.0"))
  info <- jsonlite::read_json(fs::path(out, "mirror-config.json"))
  stamp <- as.POSIXct(info$created, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  expect_lt(abs(as.numeric(difftime(stamp, Sys.time(), units = "mins"))), 5)
})

test_that("packages mode is the default, bundles dependencies, and records no base_url", {
  repo <- local_fixture_repo(list(
    alpha = c(Version = "1.0", Imports = "beta"),
    beta = c(Version = "1.0")
  ))
  out <- local_mirror_out(repo)
  mirror <- suppressMessages(collection_mirror(out, "alpha"))
  # [R] the mirror's path, not a build result.
  expect_identical(mirror, out)
  expect_setequal(
    unname(read.dcf(fs::path(mirror_contrib(out), "PACKAGES"))[, "Package"]),
    c("alpha", "beta")
  )
  info <- jsonlite::read_json(fs::path(out, "mirror-config.json"))
  expect_equal(info$mode, "packages")
  expect_false("base_url" %in% names(info))
  # The replacement body keeps the kill-switch worker.
  expect_match(
    read_text(fs::path(out, "sw.js")),
    "self.registration.unregister()",
    fixed = TRUE
  )
})

test_that("an unknown share-links mode or a missing dest is refused before anything is written", {
  out <- fs::path(withr::local_tempdir(), "mirror")
  expect_error(collection_mirror(out, share_links = "closed"), "share_links")
  expect_error(collection_mirror(c("a", "b")), "dest")
  expect_false(fs::dir_exists(out))
})

test_that("a mirror includes LICENSES for its engine and every package it carries", {
  repo <- local_fixture_repo(list(
    alpha = c(Version = "1.0", Imports = "beta", License = "MIT"),
    beta = c(Version = "1.0", License = "GPL-3")
  ))
  out <- local_mirror_out(repo)
  suppressMessages(collection_mirror(out, "alpha"))

  lic <- fs::path(out, "LICENSES")
  expect_setequal(
    as.character(fs::path_file(fs::dir_ls(lic))),
    c("webrarian.md", "exlibris.md", "THIRD-PARTY-r.md", "webR.md", "PACKAGES.md", "index.html")
  )
  expect_match(
    read_text(fs::path(lic, "webrarian.md")),
    "generated this mirror",
    fixed = TRUE
  )
  pkgs <- read_text(fs::path(lic, "PACKAGES.md"))
  expect_match(pkgs, "This mirror bundles 2 R packages", fixed = TRUE)
  expect_match(
    pkgs,
    sprintf("| beta | 1.0 | GPL-3 | <%s/src/contrib/beta_1.0.tar.gz> |", repo$url),
    fixed = TRUE
  )
  webr <- read_text(fs::path(lic, "webR.md"))
  expect_match(webr, sprintf("This mirror runs webR %s", default_webr_version()), fixed = TRUE)
  expect_match(webr, "GNU GENERAL PUBLIC LICENSE", fixed = TRUE)
})

test_that("an empty mirror says it bundles no packages", {
  repo <- local_fixture_repo(list())
  out <- local_mirror_out(repo)
  suppressMessages(collection_mirror(out))
  expect_match(
    read_text(fs::path(out, "LICENSES", "PACKAGES.md")),
    "This mirror bundles no R packages.",
    fixed = TRUE
  )
})
