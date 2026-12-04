# The engine lives under webr/v<version>/, and the page itself may live under
# a sub-path (a GitHub Pages project site). webR resolves engine-base-url and
# the package repositories inside its worker, so they must reach it as
# absolute URLs (viewer_url_resolver_script()). This boots a real
# engine and installs a real bundled package.

# Serve `site` at `prefix` with the isolation headers webR needs. Everything
# outside the prefix (the browser's /favicon.ico) is a 404 from httpuv's I/O
# thread: an R request handler could not run while chromote blocks the session.
serve_under_prefix <- function(site, prefix, env = parent.frame()) {
  empty <- withr::local_tempdir(.local_envir = env)
  paths <- stats::setNames(
    list(
      httpuv::staticPath(site, indexhtml = TRUE, fallthrough = FALSE, headers = isolation_headers),
      httpuv::staticPath(empty, indexhtml = FALSE, fallthrough = FALSE)
    ),
    c(prefix, "/")
  )
  paste0(local_static_server(paths, env = env), prefix, "/")
}

# check.R lines that print GLUE_OK 2 once glue loads.
glue_check <- c("library(glue)", 'cat(glue("GLUE_OK {1 + 1}"), "\\n")')

# A site, with its engine bundled, whose page runs `check` (check.R's lines) at start-up; `...`
# goes to settings_set(). Returns the built site.
local_check_site <- function(check, ..., env = parent.frame()) {
  root <- local_collection(env = env, bundle_engine = TRUE)
  writeLines(check, fs::path(root, "check.R"))
  suppressMessages(settings_set(
    root,
    "files.include" = list("check.R"),
    "repl.auto-run" = list("check.R"),
    ...
  ))
  suppressMessages(bind(root))
  fs::path(root, "_site")
}

# An offline site (build.offline: true) that bundles glue and runs check.R.
local_offline_glue_site <- function(env = parent.frame()) {
  local_check_site(
    glue_check,
    "packages.prebuilt" = list("glue"),
    "build.offline" = TRUE,
    env = env
  )
}

terminal_shows <- function(text) {
  sprintf(
    "((document.querySelector('.xterm-rows') || document.body).innerText || '').indexOf(%s) >= 0",
    jsonlite::toJSON(text, auto_unbox = TRUE)
  )
}

# Waits for the page's terminal to show `text`; a failure reports the page's console errors.
expect_terminal_shows <- function(page, text, timeout = 180) {
  expect_true(
    page$wait_for(terminal_shows(text), timeout = timeout),
    info = paste(page$errors(), collapse = " | ")
  )
}

test_that("an offline site served from a sub-path boots its versioned engine and installs a bundled package", {
  skip_unless_browser(online = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = fs::path(tempdir(), "webrarian-test-cache"))

  site <- local_offline_glue_site()
  wire <- read_site_config(site)
  version <- wire[["engine-version"]]
  expect_true(fs::file_exists(fs::path(site, "webr", paste0("v", version), "R.wasm")))
  # glue is in the library image alone: no repo/, so the page has no package source and attaches
  # glue from the mounted image.
  expect_false(fs::dir_exists(fs::path(site, "repo")))
  expect_length(unlist(wire$packages[["library-images"]]), 1L)
  expect_equal(wire[["engine-base-url"]], sprintf("./webr/v%s/", version))
  expect_null(wire$packages[["repo-url"]])
  expect_length(wire$packages$repos, 0L)
  expect_true(wire$offline)

  page <- local_browser_page(serve_under_prefix(site, "/course"))
  page$navigate()
  expect_terminal_shows(page, "GLUE_OK 2")
})

# Parent spec, "Offline sites and share links": on an offline site an open
# link's ?packages= can add only bundled packages; anything else ends with a
# ✗ and a reason, never a request to another origin.
test_that("an offline site fails a link's unbundled package with a reason, and names no other origin", {
  skip_unless_browser(online = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = fs::path(tempdir(), "webrarian-test-cache"))

  url <- serve_under_prefix(local_offline_glue_site(), "/course")
  origin <- sub("^(https?://[^/]+).*$", "\\1", url)
  # R6 is on repo.r-wasm.org but not in this site's library image.
  page <- local_browser_page(paste0(url, "?packages=R6"))
  seen <- new.env()
  seen$urls <- character()
  page$session$Network$enable()
  page$session$Network$requestWillBeSent(callback_ = function(msg) {
    seen$urls <- c(seen$urls, msg$request$url)
  })
  page$navigate()

  expect_terminal_shows(page, "✗ R6: ")
  expect_true(page$wait_for(terminal_shows("GLUE_OK 2"), timeout = 60))

  # What the page hands webR's worker: the offline flag, and every engine and
  # package source on the site's own origin (after the resolver script). With
  # the defaults the site ships no repo/, so there is no package source at all.
  expect_true(isTRUE(page$eval("window.__VIEWER_CONFIG__.offline === true")))
  sources <- jsonlite::fromJSON(page$eval(paste0(
    "JSON.stringify([window.__VIEWER_CONFIG__['engine-base-url'], ",
    "window.__VIEWER_CONFIG__.packages['repo-url']]",
    ".concat(window.__VIEWER_CONFIG__.packages.repos || [])",
    ".filter(function (s) { return s != null; }))"
  )))
  expect_true(all(startsWith(sources, paste0(origin, "/"))), info = paste(sources, collapse = " "))
  # Every request the page itself made stayed on the origin. (CDP's page
  # session does not report a dedicated worker's own fetches; checked in a
  # scratch run on 2026-09-25. The worker can only reach the sources above.)
  off_origin <- seen$urls[!startsWith(seen$urls, origin) & !grepl("^(data|blob):", seen$urls)]
  expect_length(off_origin, 0L)
})

# The viewer links the site's licenses (the license exception):
# LICENSES/index.html, which emit_licenses() writes into every site.
test_that("a built site's footer links to its LICENSES page, and the link resolves", {
  skip_unless_browser(online = TRUE)

  # local_collection() builds with build.bundle-engine: false, so the engine comes from the CDN;
  # the footer is drawn before the engine finishes booting.
  root <- local_collection()
  suppressMessages(bind(root))
  site <- fs::path(root, "_site")
  expect_true(fs::file_exists(fs::path(site, "LICENSES", "index.html")))

  page <- local_browser_page(serve_under_prefix(site, "/course"))
  page$navigate()
  expect_true(
    page$wait_for("!!document.querySelector('.shell-footer a')", timeout = 60),
    info = paste(page$errors(), collapse = " | ")
  )
  expect_identical(page$eval("document.querySelector('.shell-footer a').textContent"), "Licenses")
  expect_identical(
    page$eval("document.querySelector('.shell-footer a').getAttribute('href')"),
    "LICENSES/index.html"
  )
  expect_true(page$eval(paste0(
    "fetch(new URL(document.querySelector('.shell-footer a').getAttribute('href'), document.baseURI))",
    ".then(function (r) { return r.ok ? r.text() : ''; })",
    ".then(function (t) { return t.indexOf('<title>Licenses</title>') >= 0; })"
  )))
})

# exlibris mounts the image and installs nothing: the package loads
# from /exlibris/library/1, not from R's own library.
test_that("a site that bundles its packages loads them from the mounted library image", {
  skip_unless_browser(online = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = fs::path(tempdir(), "webrarian-test-cache"))

  # The real engine and glue, bundled (this test downloads them into the cache above).
  site <- local_check_site(
    c(glue_check, 'cat("GLUE_FROM", find.package("glue"), "\\n")'),
    "packages.prebuilt" = list("glue")
  )
  expect_length(unlist(read_site_config(site)$packages[["library-images"]]), 1L)

  page <- local_browser_page(serve_under_prefix(site, "/course"))
  page$navigate()
  expect_terminal_shows(page, "GLUE_FROM /exlibris/library/1/glue")
  expect_true(grepl("GLUE_OK 2", page$terminal_text(), fixed = TRUE))
})

# build.package-repo: true ships repo/ beside the image (getting-started.qmd,
# "Site contents"). The page still loads its packages from the image, and the
# console's install.packages() searches the site's own repo/ first.
test_that("a site that ships repo/ beside its image loads from the image and searches its repo/ first", {
  skip_unless_browser(online = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = fs::path(tempdir(), "webrarian-test-cache"))

  site <- local_check_site(
    c(
      glue_check,
      'cat("GLUE_FROM", find.package("glue"), "\\n")',
      'cat("FIRST_REPO", getOption("webr_pkg_repos")[[1]], "\\n")'
    ),
    "packages.prebuilt" = list("glue"),
    "build.package-repo" = TRUE
  )
  wire <- read_site_config(site)
  expect_true(fs::dir_exists(fs::path(site, "repo")))
  expect_length(unlist(wire$packages[["library-images"]]), 1L)
  expect_equal(wire$packages[["repo-url"]], "./repo")

  url <- serve_under_prefix(site, "/course")
  page <- local_browser_page(url)
  page$navigate()
  expect_terminal_shows(page, "GLUE_FROM /exlibris/library/1/glue")
  expect_true(
    grepl(paste0("FIRST_REPO ", url, "repo"), page$terminal_text(), fixed = TRUE),
    info = page$terminal_text()
  )
})

# Serve a built site at the root of its own origin. Its repo/ answers with
# Access-Control-Allow-Origin only when `allow_origin` is TRUE, as the /repo/*
# rule in _headers (cache_rules()) and the Enterprise Mirror article's server
# configurations do.
serve_repo_origin <- function(site, allow_origin, env = parent.frame()) {
  repo_headers <- if (allow_origin) {
    c(isolation_headers, list("Access-Control-Allow-Origin" = "*"))
  } else {
    isolation_headers
  }
  paths <- list(
    "/repo" = httpuv::staticPath(
      fs::path(site, "repo"),
      indexhtml = FALSE,
      fallthrough = FALSE,
      headers = repo_headers
    ),
    "/" = httpuv::staticPath(
      site,
      indexhtml = TRUE,
      fallthrough = FALSE,
      headers = isolation_headers
    )
  )
  local_static_server(paths, env = env)
}

# Enterprise Mirror, "Installing from the mirror in your sites": a site's
# repo/ (build.package-repo: true, or a mirror's) serves pages on other
# origins, and the browser lets them install only when it answers with
# Access-Control-Allow-Origin.
test_that("a page installs from another origin's repo/ only when it answers with Access-Control-Allow-Origin", {
  skip_unless_browser(online = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = fs::path(tempdir(), "webrarian-test-cache"))

  # The site that serves glue: bundled, with repo/ shipped beside the image.
  tools <- local_collection(bundle_engine = TRUE)
  suppressMessages(settings_set(
    tools,
    "packages.prebuilt" = list("glue"),
    "build.package-repo" = TRUE
  ))
  suppressMessages(bind(tools))
  tools_site <- fs::path(tools, "_site")
  expect_true(fs::dir_exists(fs::path(tools_site, "repo")))
  closed <- serve_repo_origin(tools_site, allow_origin = FALSE)
  open <- serve_repo_origin(tools_site, allow_origin = TRUE)

  # The site that installs it, on a third origin, bundling no packages.
  # system.file() only looks: requireNamespace() on a missing package had webR
  # download it from the page's own repositories (repo.r-wasm.org here), which
  # hid the blocked install (seen 2026-12-03).
  analysis <- local_check_site(c(
    sprintf('try(webr::install("glue", repos = "%s/repo"), silent = TRUE)', closed),
    'cat("WITHOUT_HEADER", nzchar(system.file(package = "glue")), "\\n")',
    sprintf('webr::install("glue", repos = "%s/repo")', open),
    'cat("WITH_HEADER", nzchar(system.file(package = "glue")), "\\n")'
  ))

  page <- local_browser_page(serve_under_prefix(analysis, "/analysis"))
  page$navigate()
  expect_terminal_shows(page, "WITH_HEADER TRUE")
  expect_true(
    grepl("WITHOUT_HEADER FALSE", page$terminal_text(), fixed = TRUE),
    info = page$terminal_text()
  )
})

# With no library image a site ships repo/, and the page installs its bundled
# packages from there at start-up (packages.qmd, "Faster page loads"). Offline,
# ./repo is the page's only source, so GLUE_OK proves the install came from it.
test_that("an offline site without a library image installs its bundled package from its own repo/", {
  skip_unless_browser(online = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = fs::path(tempdir(), "webrarian-test-cache"))

  site <- local_check_site(
    glue_check,
    "packages.prebuilt" = list("glue"),
    "build.offline" = TRUE,
    "build.library-image" = FALSE
  )
  wire <- read_site_config(site)
  expect_null(wire$packages[["library-images"]])
  expect_equal(wire$packages[["repo-url"]], "./repo")
  expect_length(wire$packages$repos, 0L)

  page <- local_browser_page(serve_under_prefix(site, "/course"))
  page$navigate()
  expect_terminal_shows(page, "GLUE_OK 2")
})
