test_that("KST snapshots are checked against chapter page indexes", {
  kst_dir <- system.file("extdata", "KST", package = "SoilKnowledgeBase")
  expect_true(nzchar(kst_dir))

  snapshots <- list(
    list(file = "2014_KST_EN.txt", language = "EN", edition = "12th"),
    list(file = "2014_KST_SP.txt", language = "SP", edition = "12th"),
    list(file = "2022_KST_EN.txt", language = "EN", edition = "13th")
  )

  for (snapshot in snapshots) {
    content <- readLines(file.path(kst_dir, snapshot$file), warn = FALSE)
    expect_true(
      .valid_KST_text_snapshot(
        content,
        snapshot$language,
        snapshot$edition
      ),
      info = snapshot$file
    )
  }

  expect_false(
    .valid_KST_text_snapshot(
      "not a KST snapshot",
      language = "EN",
      edition = "12th"
    )
  )
})

test_that("KST builders warn and use cached snapshots when updates fail", {
  source_dir <- system.file("extdata", "KST", package = "SoilKnowledgeBase")
  expect_true(nzchar(source_dir))

  work_dir <- tempfile("KST-refresh-fallback-")
  cache_dir <- file.path(work_dir, "inst", "extdata", "KST")
  dir.create(cache_dir, recursive = TRUE)
  expect_true(all(file.copy(
    list.files(source_dir, full.names = TRUE),
    cache_dir,
    recursive = TRUE
  )))

  original_dir <- setwd(work_dir)
  on.exit(setwd(original_dir), add = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  testthat::local_mocked_bindings(
    download_KST = function(...) FALSE,
    .package = "SoilKnowledgeBase"
  )

  expect_warning(
    result_12 <- create_KST(download_pdf = TRUE),
    "Using cached KST 12th edition"
  )
  expect_true(result_12)

  expect_warning(
    result_13 <- create_KST13(download_pdf = TRUE),
    "Using cached KST 13th edition"
  )
  expect_true(result_13)
})
