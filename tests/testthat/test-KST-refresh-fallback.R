test_that("KST snapshots are checked against chapter page indexes", {
  local_mocked_bindings(
    get_chapter_markers = function(...) c("CHAPTER ONE", "CHAPTER TWO"),
    .package = "SoilKnowledgeBase"
  )

  valid_content <- c("\f1", "CHAPTER ONE", "\f2", "CHAPTER TWO", "\f3")
  expect_true(.valid_KST_text_snapshot(valid_content, "EN", "12th"))

  expect_false(
    .valid_KST_text_snapshot(
      c("\f1", "CHAPTER ONE", "\f2"),
      language = "EN",
      edition = "12th"
    )
  )
})

test_that("KST builders use cached snapshots only when available", {
  cached_snapshot <- tempfile("KST-cache-")
  on.exit(unlink(cached_snapshot), add = TRUE)
  writeLines("cached text", cached_snapshot)

  expect_warning(
    expect_true(.kst_snapshot_available(FALSE, cached_snapshot, TRUE, "12th")),
    "Using cached KST 12th edition"
  )

  expect_true(.kst_snapshot_available(FALSE, cached_snapshot, FALSE, "13th"))
  expect_true(.kst_snapshot_available(TRUE, cached_snapshot, TRUE, "12th"))
  expect_false(.kst_snapshot_available(FALSE, paste0(cached_snapshot, ".missing"), TRUE, "12th"))
})
