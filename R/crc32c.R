# CRC32C (Castagnoli, reflected polynomial 0x82F63B78) in base R.
#
# R's integers are signed 32-bit and 0x80000000 is NA_integer_, so every
# 32-bit value is kept as two 16-bit halves (hi, lo) that bitwXor() and
# friends handle safely.
#
# A byte-at-a-time loop in R manages well under 1 MB/s, too slow for
# 16 MiB download ranges. CRC is linear over GF(2), so the input is cut into
# k blocks of L bytes that are run side by side (one vectorised step per byte
# position), then joined: register(s, A + B) = Z_L(register(s, A)) xor
# register(0, B), where Z_L is the effect of L zero bytes, applied through
# four 256-entry tables.

crc_env <- new.env(parent = emptyenv())

crc_table <- function() {
  if (!is.null(crc_env$hi)) return(crc_env)
  poly_hi <- 0x82F6L
  poly_lo <- 0x3B78L
  hi <- integer(256)
  lo <- integer(256)
  for (n in 0:255) {
    h <- 0L
    l <- n
    for (k in 1:8) {
      odd <- bitwAnd(l, 1L) == 1L
      l <- bitwOr(bitwShiftR(l, 1L), bitwShiftL(bitwAnd(h, 1L), 15L))
      h <- bitwShiftR(h, 1L)
      if (odd) {
        h <- bitwXor(h, poly_hi)
        l <- bitwXor(l, poly_lo)
      }
    }
    hi[n + 1L] <- h
    lo[n + 1L] <- l
  }
  crc_env$hi <- hi
  crc_env$lo <- lo
  crc_env$zero <- list()
  crc_env
}

# Runs `bytes` (an integer matrix, one row per block, or a vector for one
# block) through registers (hi, lo), one per block.
crc_blocks <- function(hi, lo, bytes) {
  t <- crc_table()
  th <- t$hi
  tl <- t$lo
  if (is.matrix(bytes)) {
    for (i in seq_len(ncol(bytes))) {
      idx <- bitwAnd(bitwXor(lo, bytes[, i]), 255L) + 1L
      lo <- bitwXor(bitwOr(bitwShiftR(lo, 8L), bitwShiftL(bitwAnd(hi, 255L), 8L)), tl[idx])
      hi <- bitwXor(bitwShiftR(hi, 8L), th[idx])
    }
  } else {
    for (b in bytes) {
      idx <- bitwAnd(bitwXor(lo, b), 255L) + 1L
      lo <- bitwXor(bitwOr(bitwShiftR(lo, 8L), bitwShiftL(bitwAnd(hi, 255L), 8L)), tl[idx])
      hi <- bitwXor(bitwShiftR(hi, 8L), th[idx])
    }
  }
  list(hi = hi, lo = lo)
}

# Tables for Z_L: entry v of table j is Z_L applied to the register whose
# byte j is v and the others 0. Cached per L.
zero_tables <- function(L) {
  t <- crc_table()
  key <- as.character(L)
  if (!is.null(t$zero[[key]])) return(t$zero[[key]])
  v <- 0:255
  hi0 <- c(integer(256), integer(256), v, bitwShiftL(v, 8L))
  lo0 <- c(v, bitwShiftL(v, 8L), integer(256), integer(256))
  zeros <- matrix(0L, nrow = 1024, ncol = L)
  r <- crc_blocks(hi0, lo0, zeros)
  z <- list(hi = matrix(r$hi, nrow = 256), lo = matrix(r$lo, nrow = 256))
  if (length(t$zero) > 8) t$zero <- list()
  t$zero[[key]] <- z
  z
}

apply_zero <- function(z, hi, lo) {
  i1 <- bitwAnd(lo, 255L) + 1L
  i2 <- bitwShiftR(lo, 8L) + 1L
  i3 <- bitwAnd(hi, 255L) + 1L
  i4 <- bitwShiftR(hi, 8L) + 1L
  list(
    hi = bitwXor(bitwXor(z$hi[i1, 1], z$hi[i2, 2]), bitwXor(z$hi[i3, 3], z$hi[i4, 4])),
    lo = bitwXor(bitwXor(z$lo[i1, 1], z$lo[i2, 2]), bitwXor(z$lo[i3, 3], z$lo[i4, 4]))
  )
}

# Feeds raw bytes into a running register list(hi, lo) and returns the new
# register (before the final inversion).
crc32c_update <- function(state, x) {
  n <- length(x)
  if (n == 0) return(state)
  bytes <- as.integer(x)
  L <- max(256L, as.integer(ceiling(sqrt(n))))
  k <- n %/% L
  if (k < 2) return(crc_blocks(state$hi, state$lo, bytes))
  m <- matrix(bytes[seq_len(k * L)], nrow = k, ncol = L, byrow = TRUE)
  start_hi <- c(state$hi, integer(k - 1))
  start_lo <- c(state$lo, integer(k - 1))
  r <- crc_blocks(start_hi, start_lo, m)
  z <- zero_tables(L)
  hi <- r$hi[1]
  lo <- r$lo[1]
  for (j in 2:k) {
    s <- apply_zero(z, hi, lo)
    hi <- bitwXor(s$hi, r$hi[j])
    lo <- bitwXor(s$lo, r$lo[j])
  }
  if (k * L < n) {
    return(crc_blocks(hi, lo, bytes[(k * L + 1):n]))
  }
  list(hi = hi, lo = lo)
}

crc32c_init <- function() list(hi = 0xFFFFL, lo = 0xFFFFL)

crc32c_hex <- function(state) {
  sprintf("%04x%04x", bitwXor(state$hi, 0xFFFFL), bitwXor(state$lo, 0xFFFFL))
}

#' CRC32C of bytes or a file
#'
#' Computes the CRC32C (Castagnoli) checksum the API reports for stored
#' files and asks for when an upload starts, as 8 lowercase hexadecimal
#' digits (the 32-bit value written big-endian). Pure R, so slower than a
#' compiled checksum: about 17 MB a second where it was tested.
#'
#' @param x A raw vector, a single character string (its UTF-8 bytes), or
#'   with `file = TRUE` the path of a file.
#' @param file `TRUE` when `x` is a file path; the file is read in 16 MiB
#'   pieces.
#' @return A string such as `"e3069283"`.
#' @export
#' @examples
#' crc32c(charToRaw("123456789"))   # "e3069283"
crc32c <- function(x, file = FALSE) {
  state <- crc32c_init()
  if (isTRUE(file)) {
    con <- file(x, "rb")
    on.exit(close(con))
    repeat {
      piece <- readBin(con, "raw", n = max_range)
      if (length(piece) == 0) break
      state <- crc32c_update(state, piece)
    }
  } else {
    if (is.character(x)) x <- charToRaw(enc2utf8(x))
    if (!is.raw(x)) stop(config_error("x must be a raw vector, a string or a file path."))
    state <- crc32c_update(state, x)
  }
  crc32c_hex(state)
}
