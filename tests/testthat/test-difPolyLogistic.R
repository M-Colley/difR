test_that("difPolyLogistic works without VGAM attached to the search path", {
  expect_false("package:VGAM" %in% search())

  set.seed(1)
  data <- as.data.frame(matrix(sample(0:2, 100 * 10, TRUE), 100, 10))
  names(data) <- paste0("Item", 1:10)
  group <- rep(0:1, each = 50)

  for (dif_type in c("both", "udif", "nudif")) {
    res <- difPolyLogistic(
      Data = data,
      group = group,
      focal.name = 1,
      type = dif_type
    )
    expect_s3_class(res, "Logistic")
    expect_length(res$LogistikPoly, 10)
    expect_true(all(is.finite(res$LogistikPoly)))
    expect_true(all(is.finite(res$deltaR2)))
  }

  res_wald <- difPolyLogistic(
    Data = data,
    group = group,
    focal.name = 1,
    type = "both",
    criterion = "Wald"
  )
  expect_s3_class(res_wald, "Logistic")
  expect_true(all(is.finite(res_wald$LogistikPoly)))

  res_rest <- difPolyLogistic(
    Data = data,
    group = group,
    focal.name = 1,
    match = "restscore",
    purify = FALSE
  )
  expect_s3_class(res_rest, "Logistic")
  expect_true(all(is.finite(res_rest$LogistikPoly)))
})
