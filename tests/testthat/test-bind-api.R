# bind() and clean_shelves() have one source for the output directory. Their signatures are
# in test-public-api.R.

test_that("bind() and clean_shelves() use build.output-dir", {
  root <- local_collection()
  set_output_dir(root, "public")
  suppressMessages(bind(root))
  expect_true(fs::file_exists(fs::path(root, "public", "index.html")))
  expect_false(fs::dir_exists(fs::path(root, "_site")))
  suppressMessages(clean_shelves(root))
  expect_false(fs::dir_exists(fs::path(root, "public")))
})
