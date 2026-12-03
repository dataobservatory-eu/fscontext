# Ordinary relative paths ------------------------------------------------

test_that("storage_relative_path preserves relative filesystem locators", {
  root <- "/archive"
  paths <- c("/archive/a.txt", "/archive/subfolder/b.txt")

  expect_identical(
    storage_relative_path(paths, root),
    c("a.txt", "subfolder/b.txt")
  )
})


# Long paths -------------------------------------------------------------

test_that("storage_relative_path supports paths exceeding 260 characters", {
  root <- "V:/archive"
  relative <- paste(c(rep("recording_session", 20), "audio.wav"),
    collapse = "/"
  )
  path <- paste0(root, "/", relative)

  expect_gt(nchar(path), 260L)
  expect_identical(storage_relative_path(path, root), relative)
})


# Cross-platform path representations ------------------------------------

test_that("storage_relative_path supports different filesystem roots", {
  expect_identical(
    storage_relative_path("C:/archive/a.txt", "C:/archive"), "a.txt"
  )
  expect_identical(
    storage_relative_path("V:/a.txt", "V:/"), "a.txt"
  )
  expect_identical(
    storage_relative_path("/a.txt", "/"), "a.txt"
  )
  expect_identical(
    storage_relative_path("/Volumes/archive/a.txt", "/Volumes/archive"),
    "a.txt"
  )
  expect_identical(
    storage_relative_path("//server/share/a.txt", "//server/share"),
    "a.txt"
  )
})


# Unicode preservation ---------------------------------------------------

test_that("storage_relative_path preserves Unicode characters", {
  root <- "V:/Felvételek"
  relative <- "Árvíztűrő tükörfúrógép/felvétel_őű.wav"
  path <- paste0(root, "/", relative)

  expect_identical(storage_relative_path(path, root), relative)
})


# Trailing separators ----------------------------------------------------

test_that("storage_relative_path handles trailing root separators", {
  expect_identical(
    storage_relative_path("/archive/a.txt", "/archive/"), "a.txt"
  )
  expect_identical(
    storage_relative_path("/archive/a.txt", "/archive"), "a.txt"
  )
})


# Empty inputs -----------------------------------------------------------

test_that("storage_relative_path handles empty path vectors", {
  expect_identical(
    storage_relative_path(character(), "/archive"), character()
  )
})


# Incorrect root attribution ---------------------------------------------

test_that("storage_relative_path rejects paths outside the root", {
  expect_error(
    storage_relative_path("/other/a.txt", "/archive"),
    "Observed paths must be within the root."
  )

  expect_error(
    storage_relative_path("/archive-backup/a.txt", "/archive"),
    "Observed paths must be within the root."
  )
})
