# chromote helpers shared by the browser tests.

# Skips a test that drives headless Chrome: never on CRAN, and only with chromote, httpuv and a
# Chrome to drive. `online = TRUE` also needs the internet, for a page that loads its engine or
# packages from it.
skip_unless_browser <- function(online = FALSE) {
  skip_on_cran()
  if (online) {
    skip_if_offline()
  }
  skip_if_not_installed("chromote")
  skip_if_not_installed("httpuv")
  skip_if(is.null(chromote::find_chrome()), "No Chrome/Chromium available")
  use_temporary_chrome_profile()
}

# Headless Chrome started without a profile directory leaves one behind in the
# home directory each time. This one goes with the R session.
use_temporary_chrome_profile <- function() {
  args <- chromote::get_chrome_args()
  if (!any(startsWith(args, "--user-data-dir="))) {
    profile <- file.path(tempdir(), "chrome-profile")
    chromote::set_chrome_args(c(args, paste0("--user-data-dir=", profile)))
  }
}

local_browser_page <- function(url, env = parent.frame()) {
  b <- chromote::ChromoteSession$new()
  withr::defer(b$close(), envir = env)

  # Collect console.error, uncaught errors and unhandled rejections before any
  # page script runs, so a boot failure surfaces as text, not a bare timeout.
  b$Page$enable()
  b$Page$addScriptToEvaluateOnNewDocument(
    source = paste0(
      "window.__consoleErrors__ = [];",
      "window.addEventListener('error', function(e){ window.__consoleErrors__.push(String(e.message)); });",
      "window.addEventListener('unhandledrejection', function(e){ window.__consoleErrors__.push('unhandledrejection: ' + String(e.reason)); });",
      "(function(){ var o = console.error; console.error = function(){ window.__consoleErrors__.push(Array.prototype.map.call(arguments, String).join(' ')); return o.apply(console, arguments); }; })();"
    )
  )

  page <- list(session = b, url = url)
  page$navigate <- function(to = url) {
    load_fired <- b$Page$loadEventFired(wait_ = FALSE)
    b$Page$navigate(to, wait_ = FALSE)
    b$wait_for(load_fired)
    invisible(TRUE)
  }
  page$eval <- function(expr) {
    b$Runtime$evaluate(expr, awaitPromise = TRUE)$result$value
  }
  page$wait_for <- function(expr, timeout = 120) {
    deadline <- Sys.time() + timeout
    repeat {
      if (isTRUE(page$eval(expr))) {
        return(TRUE)
      }
      if (Sys.time() > deadline) {
        return(FALSE)
      }
      Sys.sleep(0.5)
    }
  }
  page$terminal_text <- function() {
    page$eval(paste0(
      "((document.querySelector('.xterm-rows') || ",
      "document.querySelector('.terminal-container') || ",
      "document.body).innerText || '')"
    ))
  }
  page$errors <- function() {
    jsonlite::fromJSON(page$eval("JSON.stringify(window.__consoleErrors__ || [])"))
  }
  page
}
