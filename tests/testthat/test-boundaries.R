library(testthat)
source(here::here("R", "functions.R"))
# Offline: file:// URLs stand in for msna-sampling's GitHub release.

make_zip <- function(path, layers) {
  src <- tempfile("layers")
  dir.create(src)
  for (name in names(layers)) writeLines(layers[[name]], file.path(src, name))
  zip::zipr(path, file.path(src, names(layers)))
  path
}

setup_root <- function() {
  root <- tempfile("repo")
  dir.create(root)
  root
}

file_url <- function(path) {
  path <- normalizePath(path, winslash = "/")
  paste0("file://", if (startsWith(path, "/")) "" else "/", path)
}

cfg_for <- function(zip_path, sha256) {
  list(url = file_url(zip_path), sha256 = sha256,
       local_dir = "no-sibling-checkout", zip = "data/raw/b.shp.zip", dir = "data/raw/boundaries")
}

test_that("a sibling msna-sampling download is used as it is", {
  root <- setup_root()
  dir.create(file.path(root, "sibling"))
  file.create(file.path(root, "sibling", "nga_admin2.shp"))
  b <- list(local_dir = "sibling", url = "file:///nowhere", sha256 = "x")
  expect_equal(boundaries_dir(b, root), file.path(root, "sibling"))
})

test_that("the release zip is downloaded, checked and extracted again when it changes", {
  root <- setup_root()
  published <- make_zip(tempfile(fileext = ".zip"), list(nga_admin2.shp = "v1", nga_admin2_em.shp = "old"))
  b <- cfg_for(published, file_sha256(published))
  dir <- boundaries_dir(b, root)
  expect_equal(readLines(file.path(dir, "nga_admin2.shp")), "v1")
  expect_equal(readLines(file.path(dir, ".zip_sha256")), b$sha256)

  published2 <- make_zip(tempfile(fileext = ".zip"), list(nga_admin2.shp = "v2"))
  b2 <- cfg_for(published2, file_sha256(published2))
  dir <- boundaries_dir(b2, root)
  expect_equal(readLines(file.path(dir, "nga_admin2.shp")), "v2")
  expect_false(file.exists(file.path(dir, "nga_admin2_em.shp")))

  # pinned zip already there: no download at all
  b2$url <- "file:///nowhere/offline.zip"
  expect_equal(boundaries_dir(b2, root), dir)
})

test_that("a zip with the wrong SHA-256 stops the step", {
  root <- setup_root()
  published <- make_zip(tempfile(fileext = ".zip"), list(nga_admin2.shp = "republished"))
  expect_error(boundaries_dir(cfg_for(published, strrep("0", 64)), root), "SHA-256 mismatch")
  expect_false(dir.exists(file.path(root, "data/raw/boundaries")))
})
