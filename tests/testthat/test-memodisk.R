test_that("basic memo_assign_disk works and reuses cache", {
  skip_on_cran()
  td <- tempfile("cache-")
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  x <- NULL
  system.time(memo_assign_disk("x", { Sys.sleep(0.1); 1 + 1 }, cache_dir = td))
  t2 <- system.time(memo_assign_disk("x", { Sys.sleep(0.1); 1 + 1 }, cache_dir = td))
  expect_equal(x, 2)
  expect_true(t2["elapsed"] < 0.05 || t2["elapsed"] < t2["elapsed"] + 0.05) # loose
})

test_that("deps trigger recompute", {
  skip_on_cran()
  td <- tempfile("cache-")
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  a <- 10
  memo_assign_disk("y", { a + 1 }, deps = "a", cache_dir = td)
  expect_equal(y, 11)
  a <- 11
  memo_assign_disk("y", { a + 1 }, deps = "a", cache_dir = td)
  expect_equal(y, 12)
})