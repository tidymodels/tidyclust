test_that("fitting", {
  set.seed(1234)
  spec <- hier_clust(num_clusters = 3) |>
    set_engine("stats")

  expect_no_error(
    res <- fit(spec, ~., mtcars)
  )

  expect_no_error(
    res <- fit_xy(spec, mtcars)
  )
})

test_that("predicting", {
  set.seed(1234)
  spec <- hier_clust(num_clusters = 3) |>
    set_engine("stats")

  res <- fit(spec, ~., iris)

  preds <- predict(res, iris[c(25, 75, 125), ])

  expect_identical(
    preds,
    tibble::tibble(.pred_cluster = factor(paste0("Cluster_", 1:3)))
  )
})

test_that("all levels are preserved with 1 row predictions", {
  set.seed(1234)
  spec <- hier_clust(num_clusters = 3) |>
    set_engine("stats")

  res <- fit(spec, ~., mtcars)

  preds <- predict(res, mtcars[1, ])

  expect_identical(
    levels(preds$.pred_cluster),
    paste0("Cluster_", 1:3)
  )
})

test_that("extract_centroids() works", {
  set.seed(1234)
  spec <- hier_clust(num_clusters = 3) |>
    set_engine("stats")

  res <- fit(spec, ~., iris)

  centroids <- extract_centroids(res)

  expect_identical(
    colnames(centroids),
    c(
      ".cluster",
      "Sepal.Length",
      "Sepal.Width",
      "Petal.Length",
      "Petal.Width",
      "Speciesversicolor",
      "Speciesvirginica"
    )
  )

  expect_identical(
    centroids$.cluster,
    factor(c("Cluster_1", "Cluster_2", "Cluster_3"))
  )
})

test_that("extract_cluster_assignment() works", {
  set.seed(1234)
  spec <- hier_clust(num_clusters = 3) |>
    set_engine("stats")

  res <- fit(spec, ~., iris)

  clusters <- extract_cluster_assignment(res)

  expected <- vctrs::vec_cbind(
    tibble::tibble(
      .cluster = factor(paste0("Cluster_", cutree(res$fit, k = 3)))
    )
  )

  expect_identical(
    clusters,
    expected
  )
})

test_that("all parameters are correctly named", {
  # fixes issue #206

  param_grid <- dials::parameters(
    dials::num_clusters(range = c(2, 3)),
    linkage_method(),
    cut_height(range = c(0, 3))
  )

  expect_setequal(
    param_grid$name,
    c("num_clusters", "linkage_method", "cut_height")
  )
})

test_that("axe_data does not remove training_data needed for predict", {
  skip_if_not_installed("butcher")

  h_fit <- hier_clust(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  h_axed <- butcher::axe_data(h_fit)

  expect_false(is.null(attr(h_axed$fit, "training_data")))
  expect_equal(nrow(predict(h_axed, mtcars)), 32)
})

test_that("predict() for Ward linkage minimizes exact ESS increase", {
  x <- as.data.frame(scale(iris[, 1:4]))

  for (method in c("ward.D2", "ward.D", "ward")) {
    fit <- hier_clust(num_clusters = 3, linkage_method = method) |>
      set_engine("stats") |>
      fit(~., data = x)

    cl <- extract_cluster_assignment(fit)$.cluster
    centroids <- as.matrix(extract_centroids(fit)[, -1])
    nk <- as.numeric(table(cl))
    mat <- as.matrix(x)
    d2 <- vapply(
      seq_len(nrow(centroids)),
      \(k) rowSums(sweep(mat, 2, centroids[k, ], "-")^2),
      numeric(nrow(mat))
    )
    expected <- factor(
      levels(cl)[apply(sweep(d2, 2, nk / (nk + 1), "*"), 1, which.min)],
      levels = levels(cl)
    )

    expect_identical(predict(fit, x)$.pred_cluster, expected)
  }
})

test_that("predict() for Ward linkage handles edge cases", {
  x <- as.data.frame(scale(iris[, 1:4]))
  fit_no_k <- hier_clust(linkage_method = "ward.D2") |>
    set_engine("stats") |>
    fit(~., data = x)
  fit_k3 <- hier_clust(num_clusters = 3, linkage_method = "ward.D2") |>
    set_engine("stats") |>
    fit(~., data = x)

  expect_identical(
    predict(fit_no_k, x[1, , drop = FALSE], num_clusters = 3),
    predict(fit_k3, x[1, , drop = FALSE])
  )

  # Single-predictor fit and singleton cluster (outlier at 100 produces n_k = 1)
  df_1col <- data.frame(v = c(0, 0.1, 0.2, 100))
  fit_1col <- hier_clust(num_clusters = 2, linkage_method = "ward.D2") |>
    set_engine("stats") |>
    fit(~v, data = df_1col)

  preds_1col <- predict(fit_1col, df_1col)
  expect_identical(
    as.character(preds_1col$.pred_cluster),
    c("Cluster_1", "Cluster_1", "Cluster_1", "Cluster_2")
  )

  na_row <- x[1, , drop = FALSE]
  na_row[1, 1] <- NA_real_
  expect_identical(
    predict(fit_k3, na_row)$.pred_cluster,
    factor(NA_character_, levels = paste0("Cluster_", 1:3))
  )
})
