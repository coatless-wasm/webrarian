# End-to-end: the vendored exlibris-r viewer boots a real webR engine, hands off
# webrarian's pre-boot splash to exlibris's UI, and loads a bundled binary .rds
# from the VFS (proving the arrayBuffer path). Heavy and network-bound: gated off
# CRAN and offline runs, and requires a usable headless Chrome.
#
# exlibris-r.js does NOT expose a global webR handle (the engine lives inside the
# React tree), so boot/readiness is detected via DOM signals from exlibris's own
# shell rather than globalThis.webR:
#   - .cm-editor present         => the React shell mounted
#   - .loading-overlay detached  => exlibris finished booting *successfully*
#                                   (the overlay is only cleared on a good boot)
#   - #webrarian-loading .hidden => webrarian's host splash correctly handed off
#                                   (the splash's dismiss observer)
# Console/page errors are collected by a global collector injected before
# navigation. The bundled .rds is read by an auto-run check.R whose sentinel
# output is scraped from the xterm terminal.

test_that("vendored exlibris viewer boots webR, dismisses the splash, and reads a bundled .rds", {
  skip_unless_browser(online = TRUE)

  # Build the basic example, bundling the engine locally, with:
  #  - a binary .rds in the VFS (exercises arrayBuffer() loading), and
  #  - an auto-run check.R that reads it and prints a sentinel to the terminal.
  proj <- local_example("basic")
  data_dir <- file.path(proj, "data")
  dir.create(data_dir, showWarnings = FALSE)
  saveRDS(mtcars, file.path(data_dir, "mtcars.rds"))
  writeLines(
    'cat("RDS_NROW:", nrow(readRDS("/home/web_user/data/mtcars.rds")), "\\n")',
    file.path(proj, "check.R")
  )
  # Auto-run check.R at boot so its output streams to the terminal.
  yml_path <- file.path(proj, "_webrarian.yml")
  # Edited as raw YAML, so the key is the file's hyphenated spelling, not the snake_case one
  # the settings object uses. Assigning the R-side name here would add a second key that
  # nothing reads and leave the file with both.
  yml <- yaml::read_yaml(yml_path)
  yml$repl[["auto-run"]] <- list("check.R")
  yaml::write_yaml(yml, yml_path)

  suppressMessages(bind(proj))
  site <- file.path(proj, "_site")

  # Config is inlined into index.html as window.__VIEWER_CONFIG__ (no separate
  # webrarian-config.json). Confirm it lists the bundled .rds via a fetch path.
  index_html <- read_text(file.path(site, "index.html"))
  script_match <- regmatches(
    index_html,
    regexpr("<script>window\\.__VIEWER_CONFIG__ = (.*?);</script>", index_html, perl = TRUE)
  )
  config_json <- sub(
    "^<script>window\\.__VIEWER_CONFIG__ = (.*);</script>$",
    "\\1",
    script_match
  )
  cfg <- jsonlite::fromJSON(config_json, simplifyVector = FALSE)
  paths <- vapply(cfg$files, function(f) f[["fetch-path"]], character(1))
  # A skip here would let the only runtime test pass having checked nothing.
  expect_true(any(grepl("mtcars\\.rds$", paths)), info = "the example must bundle data/mtcars.rds")

  page <- local_browser_page(local_site_server(site))
  page$navigate()

  # 1. Cross-origin isolation active (COOP/COEP headers => webR SAB tier).
  expect_true(isTRUE(page$eval("crossOriginIsolated")))

  # 2. exlibris React shell mounted (its editor pane rendered).
  expect_true(page$wait_for("!!document.querySelector('.cm-editor')"))

  # 3. exlibris finished booting webR: its loading overlay is removed only on a
  #    successful boot, so its detachment is a real engine-ready signal.
  expect_true(page$wait_for("document.querySelector('.loading-overlay') === null"))

  # 4. webrarian's host splash handed off to exlibris (the splash's dismiss observer).
  splash_hidden <- page$eval(
    "(function(){ var el = document.getElementById('webrarian-loading'); return !el || el.classList.contains('hidden'); })()"
  )
  expect_true(isTRUE(splash_hidden))

  # 5. The auto-run check.R read the bundled binary .rds and printed the sentinel
  #    to the terminal (32 rows => the binary loaded intact through the VFS).
  saw_rows <- page$wait_for(
    "/RDS_NROW:\\s*32/.test((document.querySelector('.xterm-rows') || document.querySelector('.terminal-container') || document.body).innerText || '')"
  )
  expect_true(saw_rows)

  # 6. No console errors or uncaught exceptions during boot + auto-run.
  errs <- page$errors()
  expect_equal(length(errs), 0L, info = paste(errs, collapse = " | "))
})

test_that("every tested webR version boots with the vendored viewer (CDN engine)", {
  skip_unless_browser(online = TRUE)

  for (entry in webr_versions_table()$versions) {
    proj <- local_collection()
    writeLines('cat("ENGINE:", R.version.string, "\\n")', fs::path(proj, "engine.R"))
    suppressMessages(settings_set(
      proj,
      "webr.version" = entry$version,
      "files.include" = list("engine.R"),
      "repl.auto-run" = list("engine.R")
    ))
    suppressMessages(bind(proj))

    # Each version's server and page last only for its pass of the loop.
    local({
      page <- local_browser_page(local_site_server(fs::path(proj, "_site")))
      page$navigate()
      expected <- sprintf("ENGINE: R version %s", entry$r_version)
      saw <- page$wait_for(sprintf(
        "((document.querySelector('.xterm-rows') || document.body).innerText || '').indexOf(%s) >= 0",
        jsonlite::toJSON(expected, auto_unbox = TRUE)
      ))
      expect_true(saw, info = paste(entry$version, paste(page$errors(), collapse = " | ")))
    })
  }
})
