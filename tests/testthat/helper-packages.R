# Package sources for tests: source packages for the fake docker, and fixture repositories
# standing in for repo.r-wasm.org.

# A package's source directory, as the fake docker compiles it.
make_source_package <- function(dir, name, version = "0.1.0", imports = NULL) {
  fs::dir_create(fs::path(dir, "R"))
  writeLines(
    c(
      paste("Package:", name),
      paste("Version:", version),
      if (!is.null(imports)) paste("Imports:", imports)
    ),
    fs::path(dir, "DESCRIPTION")
  )
  writeLines("f <- function() 1", fs::path(dir, "R", "f.R"))
  dir
}

# Adds the source package `name` at pkgs/<name> in the collection at `root` and names it in
# packages.local. `...` are more DESCRIPTION fields, such as License = "MIT".
add_local_package <- function(root, name = "demotools", ...) {
  pkg <- make_source_package(fs::path(root, "pkgs", name), name)
  fields <- c(...)
  if (length(fields) > 0L) {
    write(paste0(names(fields), ": ", fields), fs::path(pkg, "DESCRIPTION"), append = TRUE)
  }
  suppressMessages(settings_set(root, "packages.local" = list(paste0("pkgs/", name))))
  invisible(pkg)
}

# The fake docker, compiling the source package `name` for whatever packages.github names.
# Returns the fake's invocation log, as local_fake_docker() does.
local_fake_github_package <- function(
  name,
  version = "0.1.0",
  imports = NULL,
  env = parent.frame()
) {
  src <- withr::local_tempdir(.local_envir = env)
  make_source_package(fs::path(src, name), name, version = version, imports = imports)
  local_fake_docker("ok", github = src, env = env)
}

# A fixture repository holding `packages` that stands in for repo.r-wasm.org
# (default_repo_url()), with the caches in a temp dir so its index is cached nowhere else.
# Returns the repository, as local_fixture_repo() does.
local_public_repo <- function(packages, env = parent.frame()) {
  local_isolated_cache(env = env)
  repo <- local_fixture_repo(packages, env = env)
  local_mocked_bindings(default_repo_url = function() repo$url, .env = env)
  repo
}

# Prebuilt names are looked up in repo.r-wasm.org: keep the index cache in a temp dir, and give
# the lookup a local port that refuses connections, so it fails quietly and nothing leaves the
# machine.
local_unreachable_repo <- function(env = parent.frame()) {
  local_isolated_cache(env = env)
  local_mocked_bindings(default_repo_url = function() "http://127.0.0.1:9", .env = env)
}

# A collection that searches two fixture repositories: dplyr in the one standing in for
# repo.r-wasm.org, and paintr in an extra one named in packages.repos. `...` goes to
# settings_set(). Returns the collection's root and the extra repository.
local_collection_with_extra_repo <- function(..., env = parent.frame()) {
  local_public_repo(list(dplyr = c(Version = "1.1.4")), env = env)
  extra <- local_fixture_repo(list(paintr = c(Version = "0.0.1")), env = env)
  root <- local_collection(env = env)
  suppressMessages(settings_set(root, "packages.repos" = list(extra$url), ...))
  list(root = root, extra = extra)
}
