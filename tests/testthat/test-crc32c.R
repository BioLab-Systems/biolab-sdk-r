test_that("crc32c matches known values", {
  expect_equal(crc32c(raw(0)), "00000000")
  expect_equal(crc32c(charToRaw("123456789")), "e3069283")
  expect_equal(crc32c("hello"), "9a71bb4c")
  # 32 zero bytes and 32 0xFF bytes, from RFC 3720 appendix B.4.
  expect_equal(crc32c(raw(32)), "8a9136aa")
  expect_equal(crc32c(as.raw(rep(255, 32))), "62a8ab43")
})

test_that("the block-parallel path agrees with byte-at-a-time and with pieces", {
  set.seed(7)
  x <- as.raw(sample(0:255, 70001, replace = TRUE))
  slow <- crc32c_hex(crc_blocks(0xFFFFL, 0xFFFFL, as.integer(x)))
  expect_equal(crc32c(x), slow)
  s <- crc32c_update(crc32c_init(), x[1:12345])
  s <- crc32c_update(s, x[12346:70001])
  expect_equal(crc32c_hex(s), slow)
  f <- withr::local_tempfile()
  writeBin(x, f)
  expect_equal(crc32c(f, file = TRUE), slow)
})
