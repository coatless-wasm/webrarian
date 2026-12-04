# Shared helpers for tests that build real collections.

# A fresh collection in its own temporary base directory, so tests can also
# create siblings of it. It holds one user file that must never be deleted.
# It loads the engine from the webR CDN (build.bundle-engine: false), so a
# bind() downloads nothing; pass bundle_engine = TRUE, usually together with
# local_fake_engine(), for a site that carries its engine and packages.
local_collection <- function(env = parent.frame(), name = "proj", bundle_engine = FALSE) {
  base <- withr::local_tempdir(.local_envir = env)
  root <- fs::path(base, name)
  fs::dir_create(root)
  suppressMessages(catalog(root, detect = FALSE))
  writeLines("precious <- TRUE", fs::path(root, "precious.R"))
  if (!isTRUE(bundle_engine)) {
    suppressMessages(settings_set(root, "build.bundle-engine" = FALSE))
  }
  root
}

# The wire config inlined into a built site's index.html.
read_site_config <- function(site) {
  wire <- read_inline_viewer_config(read_text(fs::path(site, "index.html")))
  testthat::expect_false(is.null(wire))
  wire
}

# Extract the raw JSON text of the inline window.__VIEWER_CONFIG__ script
# from a rendered index.html. Non-greedy up to the *first* "</script>" after
# the anchor - which is exactly what a real <script> tag parser does, so
# this also doubles as the "does a raw </script> truncate the tag early"
# probe: if projectName's escaping ever regressed, this capture would stop
# mid-JSON and the parse below would fail loudly.
extract_viewer_config_json <- function(html) {
  m <- regmatches(
    html,
    regexpr("<script>window\\.__VIEWER_CONFIG__ = (.*?);</script>", html, perl = TRUE)
  )
  expect_length(m, 1)
  sub("^<script>window\\.__VIEWER_CONFIG__ = (.*);</script>$", "\\1", m)
}

# The same, parsed back into an R list.
extract_viewer_config <- function(html) {
  jsonlite::fromJSON(extract_viewer_config_json(html), simplifyVector = FALSE)
}

# A new collection in a fresh temporary directory that stays the working directory until the
# calling test ends, for tests of the default path ".". `...` goes to catalog().
local_wd_collection <- function(..., env = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  suppressMessages(catalog(".", ...))
}

# A copy of an included example, deleted when the calling test ends.
local_example <- function(name, env = parent.frame()) {
  suppressMessages(collection_example(name, withr::local_tempdir(.local_envir = env)))
}

# Replace the ~40 MB webR engine download with a few placeholder files, for
# tests that build a site carrying its engine.
local_fake_engine <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    webr_assets_ensure = function(version = webr_assets_version()) {
      dir <- fs::path(tempdir(), paste0("fake-webr-engine-", version))
      if (!fs::dir_exists(dir)) {
        fs::dir_create(fs::path(dir, "vfs"))
        for (f in c("webr-worker.js", "R.js", "R.wasm", "libRblas.so", "vfs/usr.data")) {
          writeLines("fake", fs::path(dir, f))
        }
      }
      invisible(dir)
    },
    .env = env
  )
}

# bind() and clean_shelves() take the output directory from build.output-dir
# only; a test that builds elsewhere sets it first.
set_output_dir <- function(root, output_dir) {
  suppressMessages(settings_set(root, "build.output-dir" = output_dir))
  invisible(root)
}
