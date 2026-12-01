test_that("getGO works", {
  skip_if(Sys.getenv("GENESET_TEST_LIVE") != "true", "Live OSS test")
  expect_equal(getGO(org = "human",ont = "mf", data_dir = tempdir()) %>% .[[4]], "mf")
})
