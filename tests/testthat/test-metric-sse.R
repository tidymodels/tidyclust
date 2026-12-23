test_that("sse_within() errors for cluster spec", {
  spec <- tidyclust::k_means(num_clusters = 4)

  expect_snapshot(
    error = TRUE,
    sse_within(spec)
  )
})

test_that("sse_within_total() errors for cluster spec", {
  spec <- tidyclust::k_means(num_clusters = 4)

  expect_snapshot(
    error = TRUE,
    sse_within_total(spec)
  )
})

test_that("sse_total() errors for cluster spec", {
  spec <- tidyclust::k_means(num_clusters = 4)

  expect_snapshot(
    error = TRUE,
    sse_total(spec)
  )
})

test_that("sse_ratio() errors for cluster spec", {
  spec <- tidyclust::k_means(num_clusters = 4)

  expect_snapshot(
    error = TRUE,
    sse_ratio(spec)
  )
})

# Positive tests for SSE metrics

test_that("sse_within() returns expected structure", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  res <- sse_within(kmeans_fit)

  expect_named(res, c(".cluster", "wss", "n_members"))
  expect_equal(nrow(res), 3)
})

test_that("sse_within_total() returns expected structure", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  res <- sse_within_total(kmeans_fit)

  expected <- tibble::tibble(
    .metric = "sse_within_total",
    .estimator = "standard",
    .estimate = sum(sse_within(kmeans_fit)$wss)
  )

  expect_equal(res, expected)
})

test_that("sse_within_total() equals sum of sse_within()", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  within <- sse_within(kmeans_fit)
  within_total <- sse_within_total(kmeans_fit)

  expect_equal(sum(within$wss), within_total$.estimate)
})

test_that("sse_within_total() respects dist_fun when new_data is NULL", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  default_res <- sse_within_total(kmeans_fit)
  custom_res <- sse_within_total(
    kmeans_fit,
    dist_fun = function(x, y) {
      philentropy::dist_many_many(x, y, method = "manhattan")
    }
  )

  expect_false(isTRUE(all.equal(default_res$.estimate, custom_res$.estimate)))
})

test_that("sse_total() returns expected structure", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  res <- sse_total(kmeans_fit)

  expected <- tibble::tibble(
    .metric = "sse_total",
    .estimator = "standard",
    .estimate = sse_total_vec(kmeans_fit)
  )

  expect_equal(res, expected)
})

test_that("sse_ratio() is between 0 and 1", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  res <- sse_ratio(kmeans_fit)

  expected <- tibble::tibble(
    .metric = "sse_ratio",
    .estimator = "standard",
    .estimate = sse_ratio_vec(kmeans_fit)
  )

  expect_equal(res, expected)
  expect_gte(res$.estimate, 0)
  expect_lte(res$.estimate, 1)
})

test_that("sse_ratio() equals sse_within_total() / sse_total()", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  ratio <- sse_ratio(kmeans_fit)
  within_total <- sse_within_total(kmeans_fit)
  total <- sse_total(kmeans_fit)

  expect_equal(ratio$.estimate, within_total$.estimate / total$.estimate)
})

test_that("sse_within_total_vec() returns numeric value", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  expect_type(sse_within_total_vec(kmeans_fit), "double")
})

test_that("sse_total_vec() returns numeric value", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  expect_type(sse_total_vec(kmeans_fit), "double")
})

test_that("sse_ratio_vec() returns numeric value between 0 and 1", {
  kmeans_fit <- k_means(num_clusters = 3) |>
    set_engine("stats") |>
    fit(~., data = mtcars)

  res <- sse_ratio_vec(kmeans_fit)

  expect_type(res, "double")
  expect_gte(res, 0)
  expect_lte(res, 1)
})

test_that("SSE metrics match squared sums using fitted assignments for hier_clust", {
  x <- as.data.frame(scale(iris[, 1:4]))
  fit <- hier_clust(num_clusters = 3, linkage_method = "ward.D2") |>
    fit(~., data = x)

  cl <- extract_cluster_assignment(fit)$.cluster
  mat <- as.matrix(x)
  tss_ref <- sum(scale(mat, scale = FALSE)^2)
  wss_by_cluster <- vapply(
    split(as.data.frame(mat), cl),
    \(g) sum(scale(g, scale = FALSE)^2),
    numeric(1)
  )
  wss_ref <- sum(wss_by_cluster)

  expect_equal(sse_total(fit)$.estimate, tss_ref)
  expect_equal(sse_within(fit)$wss, unname(wss_by_cluster))
  expect_equal(sse_within_total(fit)$.estimate, wss_ref)
  expect_equal(sse_ratio(fit)$.estimate, wss_ref / tss_ref)
  expect_equal(
    sum(extract_fit_summary(fit)$sse_within_total_total),
    wss_ref
  )
  expect_equal(extract_fit_summary(fit)$sse_total, tss_ref)
})

test_that("sse_within_total() for hier_clust respects dist_fun when new_data is NULL", {
  x <- as.data.frame(scale(iris[, 1:4]))
  fit <- hier_clust(num_clusters = 3, linkage_method = "ward.D2") |>
    fit(~., data = x)

  default_res <- sse_within_total(fit)$.estimate
  manhattan_res <- sse_within_total(
    fit,
    dist_fun = function(a, b) {
      philentropy::dist_many_many(a, b, method = "manhattan")
    }
  )$.estimate

  expect_false(isTRUE(all.equal(default_res, manhattan_res)))
})

test_that("sse_within() and sse_within_total() handle empty Outlier level in db_clust", {
  skip_if_not_installed("dbscan")

  hdb_fit <- db_clust(min_points = 5) |>
    set_engine("hdbscan") |>
    fit(~., data = iris[, 1:4])

  hdb_cl <- extract_cluster_assignment(hdb_fit)$.cluster
  expect_identical(sum(hdb_cl == "Outlier"), 0L)

  hdb_within <- sse_within(hdb_fit)
  expect_identical(
    hdb_within$n_members,
    as.integer(table(droplevels(hdb_cl)))
  )
  expect_equal(sse_within_total(hdb_fit)$.estimate, sum(hdb_within$wss))

  db_fit <- db_clust(radius = 100, min_points = 2) |>
    set_engine("dbscan") |>
    fit(~., data = iris[, 1:4])

  db_cl <- extract_cluster_assignment(db_fit)$.cluster
  expect_identical(sum(db_cl == "Outlier"), 0L)

  db_within <- sse_within(db_fit)
  expect_identical(nrow(db_within), 1L)
  expect_identical(db_within$n_members, 150L)
  expect_equal(sse_within_total(db_fit)$.estimate, db_within$wss)
})
