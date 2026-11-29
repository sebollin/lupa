test_that("dependencias usa la primitiva unica de centinelas", {
  skip_on_cran()
  x <- c(-9, 1, 100000)
  expect_identical(
    .mascara_sentinelas_relacion(x, c(-9, 100000)),
    c(TRUE, FALSE, TRUE)
  )
  if (requireNamespace("bit64", quietly = TRUE)) {
    x64 <- bit64::as.integer64(x)
    expect_identical(
      .mascara_sentinelas_relacion(x64, c(-9, 100000)),
      c(TRUE, FALSE, TRUE)
    )
  }
})
