testthat::skip_on_cran()

testthat::skip_if_not(
  condition = check_aif_py_modules(trace = FALSE),
  message = "Necessary python modules not available"
)

# Start time
test_time_start <- Sys.time()

# SetUp-------------------------------------------------------------------------
root_path_general_data <- testthat::test_path("test_data/Embeddings")

# Load test data
imdb_embeddings <- load_from_disk(paste0(root_path_general_data, "/imdb_embeddings"))
imdb_embeddings <- imdb_embeddings$convert_to_LargeDataSetForTextEmbeddings()
imdb_embeddings <- imdb_embeddings$convert_to_EmbeddedText()

text_embeddings <- imdb_embeddings$embeddings

dims <- dim(text_embeddings)
batches <- dims[1] # cases
times <- dims[2] # chunks
features <- dims[3] # features in each chunk

example_data <- imdb_movie_reviews

k <- 5

mat <- tensor_to_matrix_c(text_embeddings, times, features)
t_features <- times * features

labels <- as.factor(as.numeric(example_data$label))

dataset <- list(
  embeddings = mat,
  labels = labels
)

aug_nums <- c(10, 100)
cycle_number_limit <- 80

for (aug_num in aug_nums) {
  test_that(paste0("knnor: aug_num = ", aug_num), {
    aug_emb <- knnor(dataset, k, aug_num, cycle_number_limit)
    # print(paste0("Number of generated cases is ", dim(aug_emb)[1], " out of ", aug_num))
    expect_equal(dim(aug_emb), c(aug_num, t_features))

    # check if new points are valid
    for (i in seq_len(dim(aug_emb)[1])) {
      ok <- knnor_is_same_class(
        new_point = aug_emb[i, ],
        dataset = mat,
        labels = labels,
        k = k
      )

      expect_equal(ok, TRUE)
    }
  })
}

test_that("tasks for synthetic cases fill every gap", {
  for (gap in 1L:10L) {
    gap_target <- factor(c(rep("a", 20L), rep("b", 20L - gap)))
    tasks <- create_sc_tasks_and_config(
      sequence_length = rep(1L, length(gap_target)),
      target = gap_target,
      max_k = 4L,
      min_k = 1L
    )
    required_cases <- vapply(tasks, function(task) as.numeric(task$required_cases), numeric(1L))
    expect_equal(sum(required_cases), gap, info = paste("gap:", gap))
    expect_true(all(required_cases > 0L), info = paste("gap:", gap))
  }
})

test_that("synthetic cases are reproducible with set.seed", {
  sc_times <- 3L
  sc_features <- 8L
  sc_pad_value <- -100L
  n_cases <- 150L

  set.seed(1L)
  sc_matrix <- matrix(data = rnorm(n_cases * sc_times * sc_features), nrow = n_cases)
  rownames(sc_matrix) <- paste0("case_", seq_len(n_cases))
  sc_sequence_length <- sample(x = seq_len(sc_times), size = n_cases, replace = TRUE)
  for (i in seq_len(n_cases)) {
    if (sc_sequence_length[i] < sc_times) {
      sc_matrix[i, (sc_sequence_length[i] * sc_features + 1L):(sc_times * sc_features)] <- sc_pad_value
    }
  }
  sc_target <- factor(sample(x = c("a", "b", "c"), size = n_cases, replace = TRUE, prob = c(0.6, 0.25, 0.15)))
  names(sc_target) <- rownames(sc_matrix)

  # The synthetic cases are generated on the workers of a cluster
  generate_cases <- function(n_cores, seed) {
    cluster <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    doParallel::registerDoParallel(cluster)
    set.seed(seed)
    results <- get_synthetic_cases_from_matrix(
      matrix_form = sc_matrix,
      times = sc_times,
      features = sc_features,
      target = sc_target,
      sequence_length = sc_sequence_length,
      method = "knnor",
      min_k = 1L,
      max_k = 4L,
      pad_value = sc_pad_value
    )
    return(results)
  }

  results_1_core <- generate_cases(n_cores = 1L, seed = 42L)
  results_1_core_repeated <- generate_cases(n_cores = 1L, seed = 42L)
  results_2_cores <- generate_cases(n_cores = 2L, seed = 42L)
  results_other_seed <- generate_cases(n_cores = 2L, seed = 7L)
  foreach::registerDoSEQ()

  expect_gt(dim(results_1_core$syntetic_embeddings)[1L], 0L)

  # Same seed: identical cases independent of the number of workers
  expect_identical(results_1_core$syntetic_embeddings, results_1_core_repeated$syntetic_embeddings)
  expect_identical(results_1_core$syntetic_targets, results_1_core_repeated$syntetic_targets)
  expect_identical(results_1_core$syntetic_embeddings, results_2_cores$syntetic_embeddings)
  expect_identical(results_1_core$syntetic_targets, results_2_cores$syntetic_targets)

  # Other seed: other cases
  expect_false(identical(results_2_cores$syntetic_embeddings, results_other_seed$syntetic_embeddings))
})

# Monitor test time
monitor_test_time_on_CI(
  start_time = test_time_start,
  test_name = "01_05_KNNOR"
)
