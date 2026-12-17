testthat::skip_on_cran()

testthat::skip_if_not(
  condition = check_aif_py_modules(trace = FALSE),
  message = "Necessary python modules not available"
)

# Start time
test_time_start <- Sys.time()

test_that("class_vector_to_py_dataset", {
  vec <- c(0, 0, 1, 1, 2, 0)
  name_vector <- c("A", "B", "C", "d", "e", "f")
  names(vec) <- name_vector
  dataset <- class_vector_to_py_dataset(vec)

  expect_s3_class(object = dataset, class = "datasets.arrow_dataset.Dataset")
  expect_equal(extract_column_from_py_dataset(dataset, "id"), name_vector)
  expect_equal(extract_column_from_py_dataset(dataset, "labels"), unname(vec))
})

test_that("hashes of text embeddings", {
  set.seed(1L)
  embeddings <- array(data = rnorm(5L * 2L * 3L), dim = c(5L, 2L, 3L))
  # Case 4 is a copy of case 1. Case 5 equals case 1 except for a single value.
  embeddings[4L, , ] <- embeddings[1L, , ]
  embeddings[5L, , ] <- embeddings[1L, , ]
  embeddings[5L, 2L, 3L] <- embeddings[5L, 2L, 3L] + 1
  rownames(embeddings) <- c("a", "b", "c", "d", "e")
  dataset <- create_embeddings_py_dataset(embeddings)

  hashes <- get_embedding_hashes(dataset)
  expect_length(hashes, 5L)
  expect_true(all(nchar(hashes) == 16L))
  expect_equal(hashes[1L], hashes[4L])
  expect_false(hashes[1L] == hashes[5L])
  expect_length(unique(hashes[1L:3L]), 3L)

  # Selection of rows (zero based)
  expect_equal(get_embedding_hashes(dataset, indices = c(3L, 1L)), hashes[c(4L, 2L)])
  expect_equal(get_embedding_hashes(dataset, indices = 2L), hashes[3L])
  expect_length(get_embedding_hashes(dataset, indices = integer(0L)), 0L)

  # Exact comparison
  expect_true(are_embeddings_identical(dataset, c(0L, 3L)))
  expect_false(are_embeddings_identical(dataset, c(0L, 4L)))

  # Ids with different embeddings across several data sets
  expect_length(get_ids_with_different_embeddings(list(dataset), list(rownames(embeddings))), 0L)
  # "a" occurs in the second data set with the embeddings of case 1 (identical)
  # "b" occurs in the second data set with the embeddings of case 5 (different)
  expect_equal(
    get_ids_with_different_embeddings(
      list(dataset, dataset),
      list(rownames(embeddings), c("a", "x", "y", "z", "b"))
    ),
    "b"
  )
  # "a" occurs in the second data set with the embeddings of case 2 (different)
  expect_equal(
    get_ids_with_different_embeddings(
      list(dataset, dataset),
      list(rownames(embeddings), c("x", "a", "y", "z", "b"))
    ),
    c("a", "b")
  )
  # Same id with identical embeddings
  expect_length(
    get_ids_with_different_embeddings(list(dataset), list(c("a", "b", "c", "a", "e"))),
    0L
  )
})

test_that("is_venv ", {
  if (Sys.getenv("CI") == "true") {
    expect_false(is_venv())
  } else {
    expect_true(is_venv())
  }
})

test_that("get_py_env_type ", {
  if (Sys.getenv("CI") == "true") {
    expect_equal(get_py_env_type(), "conda")
  } else {
    expect_equal(get_py_env_type(), "venv")
  }
})

test_that("get_py_env_type ", {
  if (Sys.getenv("CI") == "true") {
    expect_equal(get_py_env_name(), "r-reticulate")
  } else {
    expect_equal(get_py_env_name(), "aifeducation")
  }
})

test_that("get_current_conda_env and get_current_venv", {
  if (Sys.getenv("CI") == "true") {
    expect_equal(get_current_conda_env(), "r-reticulate")
    expect_error(get_current_venv())
  } else {
    expect_equal(get_current_venv(), "aifeducation")
    expect_error(get_current_conda_env())
  }
})

# Monitor test time
monitor_test_time_on_CI(
  start_time = test_time_start,
  test_name = "01_04_R_and_Python_utils"
)
