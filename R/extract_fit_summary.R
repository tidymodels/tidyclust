#' S3 method to get fitted model summary info depending on engine
#'
#' @param object a fitted [`cluster_spec`] object
#' @param ... other arguments passed to methods
#'
#' @return A list with various summary elements
#'
#' @details
#'
#' The elements `cluster_names` and `cluster_assignments` will be factors.
#'
#' @examples
#' kmeans_spec <- k_means(num_clusters = 5) |>
#'   set_engine("stats")
#'
#' kmeans_fit <- fit(kmeans_spec, ~., mtcars)
#'
#' kmeans_fit |>
#'   extract_fit_summary()
#' @export
extract_fit_summary <- function(object, ...) {
  UseMethod("extract_fit_summary")
}

#' @export
extract_fit_summary.cluster_spec <- function(
  object,
  ...,
  call = rlang::caller_env(n = 0)
) {
  cli::cli_abort(
    c(
      "This function requires a fitted model.",
      "i" = "Please use {.fn fit} on your cluster specification."
    ),
    call = call
  )
}

#' @export
extract_fit_summary.cluster_fit <- function(object, ...) {
  extract_fit_summary(object$fit, ...)
}

#' @export
extract_fit_summary.workflow <- function(object, ...) {
  extract_fit_summary(object$fit$fit$fit, ...)
}

#' @export
extract_fit_summary.kmeans <- function(
  object,
  ...,
  prefix = "Cluster_",
  labels = NULL
) {
  n_clusters <- length(object$size)
  names <- make_cluster_labels(n_clusters, prefix, labels)
  names <- factor(names)

  cluster_asignments <- factor(
    names[object$cluster],
    levels = levels(names)
  )

  centroids <- tibble::as_tibble(object$centers)

  list(
    cluster_names = names,
    centroids = centroids,
    n_members = object$size,
    sse_within_total_total = object$withinss,
    sse_total = object$totss,
    orig_labels = unname(object$cluster),
    cluster_assignments = cluster_asignments
  )
}

#' @export
extract_fit_summary.KMeansCluster <- function(
  object,
  ...,
  prefix = "Cluster_",
  labels = NULL
) {
  n_clusters <- nrow(object$centroids)
  names <- make_cluster_labels(n_clusters, prefix, labels)
  names <- factor(names)

  cluster_asignments <- factor(
    names[object$clusters],
    levels = levels(names)
  )

  centroids <- tibble::as_tibble(object$centroids)

  list(
    cluster_names = names,
    centroids = centroids,
    n_members = as.integer(object$obs_per_cluster),
    sse_within_total_total = as.numeric(object$WCSS_per_cluster),
    sse_total = object$total_SSE,
    orig_labels = object$clusters,
    cluster_assignments = cluster_asignments
  )
}

#' @export
extract_fit_summary.kproto <- function(
  object,
  ...,
  prefix = "Cluster_",
  labels = NULL
) {
  n_clusters <- nrow(object$centers)
  names <- make_cluster_labels(n_clusters, prefix, labels)
  names <- factor(names)

  cluster_asignments <- factor(
    names[object$cluster],
    levels = levels(names)
  )

  centroids <- tibble::as_tibble(object$centers)

  list(
    cluster_names = names,
    centroids = centroids,
    n_members = as.integer(object$size),
    sse_within_total_total = object$withinss,
    sse_total = object$tot.withinss,
    orig_labels = seq_len(length(table(object$cluster))),
    cluster_assignments = cluster_asignments
  )
}

#' @export
extract_fit_summary.kmodes <- function(
  object,
  ...,
  prefix = "Cluster_",
  labels = NULL
) {
  n_clusters <- nrow(object$modes)
  names <- make_cluster_labels(n_clusters, prefix, labels)
  names <- factor(names)

  cluster_asignments <- factor(
    names[object$cluster],
    levels = levels(names)
  )

  centroids <- tibble::as_tibble(object$modes)

  list(
    cluster_names = names,
    centroids = centroids,
    n_members = as.integer(object$size),
    sse_within_total_total = object$withinss,
    sse_total = object$tot.withinss,
    orig_labels = seq_len(length(table(object$cluster))),
    cluster_assignments = cluster_asignments
  )
}

#' @export
extract_fit_summary.hclust <- function(object, ...) {
  clusts <- extract_cluster_assignment(object, ...)$.cluster
  n_clust <- dplyr::n_distinct(clusts)

  training_data <- attr(object, "training_data")

  overall_centroid <- colMeans(training_data)

  by_clust <- training_data |>
    tibble::as_tibble() |>
    dplyr::mutate(
      .cluster = clusts
    ) |>
    dplyr::group_by(.cluster) |>
    tidyr::nest()

  centroids <- by_clust$data |>
    map(dplyr::summarize_all, mean) |>
    dplyr::bind_rows()

  sse_within_total_total <- map2_dbl(
    by_clust$data,
    seq_len(n_clust),
    ~ sum(
      philentropy::dist_many_many(
        as.matrix(centroids[.y, ]),
        as.matrix(.x),
        method = "euclidean"
      )^2
    )
  )

  list(
    cluster_names = unique(clusts),
    centroids = centroids,
    n_members = unname(as.integer(table(clusts))),
    sse_within_total_total = sse_within_total_total,
    sse_total = sum(
      philentropy::dist_many_many(
        t(overall_centroid),
        as.matrix(training_data),
        method = "euclidean"
      )^2
    ),
    orig_labels = NULL,
    cluster_assignments = clusts
  )
}

#' @export
extract_fit_summary.dbscan <- function(object, ...) {
  clusts <- extract_cluster_assignment(object, ...)$.cluster
  n_clust <- dplyr::n_distinct(clusts)
  training_data <- attr(object, "training_data")

  overall_centroid <- colMeans(training_data)

  by_clust <- training_data %>%
    tibble::as_tibble() %>%
    dplyr::mutate(
      .cluster = clusts
    ) %>%
    dplyr::group_by(.cluster) %>%
    tidyr::nest()

  centroids <- by_clust$data %>%
    map(dplyr::summarize_all, mean) %>%
    dplyr::bind_rows()

  outlier_idx <- which(unique(clusts) == "Outlier")

  sse_within_total_total <- map2_dbl(
    by_clust$data,
    seq_len(n_clust),
    ~ sum(
      philentropy::dist_many_many(
        as.matrix(centroids[.y, ]),
        as.matrix(.x),
        method = "euclidean"
      )
    )
  )

  clust_names <- unique(clusts)[c(outlier_idx, setdiff(1:n_clust, outlier_idx))]
  summary <- list(
    cluster_names = clust_names,
    centroids = centroids,
    n_members = unname(as.integer(table(clusts))),
    sse_within_total_total = sse_within_total_total,
    sse_total = sum(
      philentropy::dist_many_many(
        t(overall_centroid),
        as.matrix(training_data),
        method = "euclidean"
      )
    ),
    orig_labels = NULL,
    cluster_assignments = clusts
  )

  summary$centroids[outlier_idx, ] <- rep(NA, ncol(summary$centroids))
  summary$sse_within_total_total[outlier_idx] <- NA

  # reorder centroids
  summary$centroids <- summary$centroids[
    c(outlier_idx, setdiff(1:n_clust, outlier_idx)),
  ]

  summary
}

#' @export
extract_fit_summary.hdbscan <- function(object, ...) {
  clusts <- extract_cluster_assignment(object, ...)$.cluster
  n_clust <- dplyr::n_distinct(clusts)
  training_data <- attr(object, "training_data")

  overall_centroid <- colMeans(training_data)

  by_clust <- training_data %>%
    tibble::as_tibble() %>%
    dplyr::mutate(
      .cluster = clusts
    ) %>%
    dplyr::group_by(.cluster) %>%
    tidyr::nest()

  centroids <- by_clust$data %>%
    map(dplyr::summarize_all, mean) %>%
    dplyr::bind_rows()

  outlier_idx <- which(unique(clusts) == "Outlier")

  sse_within_total_total <- map2_dbl(
    by_clust$data,
    seq_len(n_clust),
    ~ sum(
      philentropy::dist_many_many(
        as.matrix(centroids[.y, ]),
        as.matrix(.x),
        method = "euclidean"
      )
    )
  )

  clust_names <- unique(clusts)[c(outlier_idx, setdiff(1:n_clust, outlier_idx))]
  summary <- list(
    cluster_names = clust_names,
    centroids = centroids,
    n_members = unname(as.integer(table(clusts))),
    sse_within_total_total = sse_within_total_total,
    sse_total = sum(
      philentropy::dist_many_many(
        t(overall_centroid),
        as.matrix(training_data),
        method = "euclidean"
      )
    ),
    orig_labels = NULL,
    cluster_assignments = clusts
  )

  if (length(outlier_idx) > 0) {
    summary$centroids[outlier_idx, ] <- rep(NA, ncol(summary$centroids))
    summary$sse_within_total_total[outlier_idx] <- NA
  }

  # reorder centroids
  summary$centroids <- summary$centroids[
    c(outlier_idx, setdiff(1:n_clust, outlier_idx)),
  ]

  summary
}

#' @export
extract_fit_summary.ms <- function(
  object,
  ...,
  prefix = "Cluster_",
  labels = NULL
) {
  n_clusters <- nrow(object$cluster.center)
  names <- make_cluster_labels(n_clusters, prefix, labels)
  names <- factor(names)

  cluster_assignments <- factor(
    names[object$cluster.label],
    levels = levels(names)
  )

  centroids <- sweep(object$cluster.center, 2, object$scaled.by, "*")
  centroids <- tibble::as_tibble(centroids, .name_repair = "minimal")
  if (ncol(centroids) > 0 && all(colnames(centroids) == "")) {
    colnames(centroids) <- colnames(object$data)
  }

  n_members <- as.integer(table(factor(
    object$cluster.label,
    levels = seq_len(n_clusters)
  )))

  list(
    cluster_names = names,
    centroids = centroids,
    n_members = n_members,
    sse_within_total_total = NULL,
    sse_total = NULL,
    orig_labels = object$cluster.label,
    cluster_assignments = cluster_assignments
  )
}

#' @export
extract_fit_summary.ms_meanShiftR <- function(
  object,
  ...,
  prefix = "Cluster_",
  labels = NULL
) {
  centroids <- meanShiftR_centers(object)
  n_clusters <- nrow(centroids)
  names <- make_cluster_labels(n_clusters, prefix, labels)
  names <- factor(names)

  cluster_assignments <- factor(
    names[object$assignment],
    levels = levels(names)
  )

  centroids <- tibble::as_tibble(centroids, .name_repair = "minimal")
  if (ncol(centroids) > 0 && all(colnames(centroids) == "")) {
    colnames(centroids) <- colnames(object$trainData)
  }

  n_members <- as.integer(table(factor(
    object$assignment,
    levels = seq_len(n_clusters)
  )))

  list(
    cluster_names = names,
    centroids = centroids,
    n_members = n_members,
    sse_within_total_total = NULL,
    sse_total = NULL,
    orig_labels = object$assignment,
    cluster_assignments = cluster_assignments
  )
}

#' @export
extract_fit_summary.Mclust <- function(object, ...) {
  clusts <- extract_cluster_assignment(object, ...)$.cluster
  n_clust <- dplyr::n_distinct(clusts)
  training_data <- attr(object, "training_data")

  overall_centroid <- colMeans(training_data)

  by_clust <- training_data %>%
    tibble::as_tibble() %>%
    dplyr::mutate(
      .cluster = clusts
    ) %>%
    dplyr::filter(.cluster != "Outlier") %>%
    dplyr::group_by(.cluster) %>%
    tidyr::nest()

  centroids <- by_clust$data %>%
    map(dplyr::summarize_all, mean) %>%
    dplyr::bind_rows()

  sse_within_total_total <- map2_dbl(
    by_clust$data,
    seq_len(n_clust),
    ~ sum(
      philentropy::dist_many_many(
        as.matrix(centroids[.y, ]),
        as.matrix(.x),
        method = "euclidean"
      )
    )
  )

  list(
    cluster_names = unique(clusts),
    centroids = centroids,
    n_members = unname(as.integer(table(clusts))),
    sse_within_total_total = sse_within_total_total,
    sse_total = sum(
      philentropy::dist_many_many(
        t(overall_centroid),
        as.matrix(training_data),
        method = "euclidean"
      )
    ),
    orig_labels = NULL,
    cluster_assignments = clusts
  )
}
