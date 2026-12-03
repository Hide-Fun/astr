test_that("astr_hash preserves order and hashes UTF-8 and raw bytes", {
  expected <- c(
    "900150983cd24fb0d6963f7d28e17f72",
    "d41d8cd98f00b204e9800998ecf8427e",
    "66ddcd97cfdeabb2f6fb8a999b4bc76f"
  )
  expect_identical(astr_hash(list("abc", raw(), "\u00e9")), expected)
  expect_identical(astr_hash(list(as.raw(c(0xc3, 0xa9)))), expected[[3L]])
  expect_identical(astr_hash(list()), character())
})
