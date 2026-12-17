testthat::skip_on_cran()
testthat::skip_if_not(
  condition = check_aif_py_modules(trace = FALSE),
  message = "Necessary python modules not available"
)

# Start time
test_time_start <- Sys.time()

# SetUp-------------------------------------------------------------------------
root_path_general_data <- testthat::test_path("test_data/Embeddings")
root_path_data <- testthat::test_path("test_data/classifier")

# SetUp datasets
# Disable tqdm progressbar
transformers$logging$disable_progress_bar()
datasets$disable_progress_bars()

# Load test data
imdb_embeddings <- load_from_disk(paste0(root_path_general_data, "/imdb_embeddings"))
current_embeddings <- imdb_embeddings$clone(deep = TRUE)
example_data <- imdb_movie_reviews

n_classes <- 2

example_data$label <- as.character(example_data$label)
example_data$label[c(251:300)] <- NA
if (n_classes > 2) {
  example_data$label[c(201:250)] <- "medium"
}
example_targets <- as.factor(example_data$label)
names(example_targets) <- example_data$id

table(example_targets)
data_targets <- example_targets
data_embeddings <- current_embeddings
table(data_targets)

# config test
folds <- c(2, 5)
methods <- c("knnor")
datasets$disable_progress_bars()

# Start Tests-------------------------------------------------------------------
test_that("DataManager - duplicated cases", {
  base_embeddings <- data_embeddings$convert_to_LargeDataSetForTextEmbeddings()$convert_to_EmbeddedText()
  base_ids <- rownames(base_embeddings$embeddings)
  labeled_ids <- base_ids[!is.na(data_targets[base_ids])]
  unlabeled_ids <- base_ids[is.na(data_targets[base_ids])]
  other_label <- function(id) {
    setdiff(levels(data_targets), as.character(data_targets[id]))[1]
  }

  # Adds copies of the cases source_ids with the ids new_ids
  extend_embeddings <- function(source_ids, new_ids) {
    extended <- base_embeddings$clone(deep = TRUE)
    embeddings <- extended$embeddings[c(base_ids, source_ids), , , drop = FALSE]
    rownames(embeddings) <- c(base_ids, new_ids)
    extended$embeddings <- embeddings
    return(extended)
  }
  extend_targets <- function(labels, new_ids) {
    extended <- factor(
      c(as.character(data_targets), labels),
      levels = levels(data_targets)
    )
    names(extended) <- c(names(data_targets), new_ids)
    return(extended)
  }
  create_data_manager <- function(embeddings, targets) {
    DataManagerClassifier$new(
      data_embeddings = embeddings,
      data_targets = targets,
      folds = 2,
      val_size = 0.25,
      class_levels = levels(data_targets),
      sc_methods = "knnor",
      sc_min_k = 1,
      sc_max_k = 10,
      trace = FALSE,
      n_cores = 1,
      pad_value = -100
    )
  }
  labeled_hashes <- function(data_manager) {
    get_embedding_hashes(data_manager$datasets$data_labeled)
  }
  unlabeled_hashes <- function(data_manager) {
    get_embedding_hashes(data_manager$datasets$data_unlabeled)
  }

  reference <- create_data_manager(base_embeddings, data_targets)
  n_labeled <- reference$datasets$data_labeled$num_rows
  n_unlabeled <- reference$datasets$data_unlabeled$num_rows

  # Copy of a labeled case with the same label: only one case is used
  data_manager <- create_data_manager(
    extend_embeddings(labeled_ids[1], "copy_same_label"),
    extend_targets(as.character(data_targets[labeled_ids[1]]), "copy_same_label")
  )
  expect_equal(data_manager$datasets$data_labeled$num_rows, n_labeled)
  expect_false(anyDuplicated(labeled_hashes(data_manager)) > 0)

  # Copy of a labeled case without label: the copy is not used as unlabeled case
  data_manager <- create_data_manager(
    extend_embeddings(labeled_ids[2], "copy_unlabeled"),
    data_targets
  )
  expect_equal(data_manager$datasets$data_labeled$num_rows, n_labeled)
  expect_equal(data_manager$datasets$data_unlabeled$num_rows, n_unlabeled)
  expect_false(any(unlabeled_hashes(data_manager) %in% labeled_hashes(data_manager)))

  # Copies of an unlabeled case: only one case is used
  data_manager <- create_data_manager(
    extend_embeddings(c(unlabeled_ids[1], unlabeled_ids[1]), c("copy_1", "copy_2")),
    data_targets
  )
  expect_equal(data_manager$datasets$data_unlabeled$num_rows, n_unlabeled)
  expect_false(anyDuplicated(unlabeled_hashes(data_manager)) > 0)

  # Copy of a labeled case with another label: all cases of the group are excluded
  expect_warning(
    data_manager <- create_data_manager(
      extend_embeddings(c(labeled_ids[3], labeled_ids[3]), c("copy_other_label", "copy_no_label")),
      extend_targets(other_label(labeled_ids[3]), "copy_other_label")
    ),
    regexp = "identical text embeddings but different labels"
  )
  expect_equal(data_manager$datasets$data_labeled$num_rows, n_labeled - 1)
  expect_equal(data_manager$datasets$data_unlabeled$num_rows, n_unlabeled)
  removed_hash <- get_embedding_hashes(reference$datasets$data_labeled)[
    reference$name_idx$labeled_data[labeled_ids[3]] + 1
  ]
  expect_false(removed_hash %in% c(labeled_hashes(data_manager), unlabeled_hashes(data_manager)))

  # The same id with different labels
  expect_error(
    create_data_manager(
      base_embeddings,
      extend_targets(other_label(labeled_ids[4]), labeled_ids[4])
    ),
    regexp = "different labels"
  )

  # The same id with different embeddings
  expect_error(
    create_data_manager(
      extend_embeddings(labeled_ids[5], labeled_ids[6]),
      data_targets
    ),
    regexp = "different text embeddings"
  )
})

for (method in methods) {
  for (fold in folds) {
    test_datamanager <- DataManagerClassifier$new(
      data_embeddings = data_embeddings,
      data_targets = data_targets,
      folds = fold,
      val_size = 0.25,
      class_levels = levels(data_targets),
      sc_methods = method,
      sc_min_k = 1,
      sc_max_k = 10,
      trace = FALSE,
      n_cores = 2,
      pad_value = -100
    )

    test_that(paste("DataManager - check for unlabeled data"), {
      expect_true(test_datamanager$contains_unlabeled_data())
    })

    test_that(paste("DataManager - get_config"), {
      config <- test_datamanager$get_config()
      expect_equal(config$n_folds, fold)
      expect_equal(config$val_size, 0.25)
      expect_equal(config$class_levels, levels(data_targets))
      expect_equal(config$features, data_embeddings$get_features())
      expect_equal(config$times, data_embeddings$get_times())
      expect_equal(config$pad_value, -100)
      expect_equal(config$sc$methods, method)
      expect_equal(config$sc$max_k, 10)
      expect_equal(config$sc$min_k, 1)
    })

    test_that(paste("DataManager - get_n_classes"), {
      expect_equal(
        test_datamanager$get_n_classes(),
        length(levels(data_targets))
      )
    })

      test_that(paste("DataManager - get_n_classes"), {
        expect_gte(
          test_datamanager$get_min_n(),
          1L
        )
    })

    for (i in 1:(test_datamanager$get_n_folds() + 1)) {
      sample <- test_datamanager$get_samples()[[i]]
      #-----------------------------------------------------------------------------
      test_that(paste("DataManager - Valid Splits", "Fold:", i), {
        # Test if no case is missing
        expect_equal(length(sample$train) + length(sample$val) + length(sample$test), length(na.omit(example_targets)))

        # Test if the splits are disjunctive
        expect_equal(length(intersect(sample$train, sample$val)), 0)
        expect_equal(length(intersect(sample$train, sample$test)), 0)
        expect_equal(length(intersect(sample$val, sample$test)), 0)
        gc()

        # Test if every class is part of a split
        expect_true(length(table(test_datamanager$datasets$data_labeled[sample$train]["labels"])) == n_classes)
        expect_true(length(table(test_datamanager$datasets$data_labeled[sample$val]["labels"])) == n_classes)
        if (i <= test_datamanager$get_n_folds()) {
          expect_true(length(table(test_datamanager$datasets$data_labeled[sample$test]["labels"])) == n_classes)
        }
        gc()

        # Test if the splits have the minimal absolute frequency
        expect_true(min(table(test_datamanager$datasets$data_labeled[sample$train]["labels"])) > 2)
        expect_true(min(table(test_datamanager$datasets$data_labeled[sample$val]["labels"])) > 1)
        if (i <= test_datamanager$get_n_folds()) {
          expect_true(min(table(test_datamanager$datasets$data_labeled[sample$test]["labels"])) > 1)
        }
        gc()

        # Test if the ratio of the labels is correct (stratified sample)
        expect_identical(
          ignore_attr = TRUE,
          tolerance = 1e-2,
          table(test_datamanager$datasets$data_labeled[sample$train]["labels"]) /
            sum(table(test_datamanager$datasets$data_labeled[sample$train]["labels"])),
          table(example_targets) / sum(table(example_targets))
        )
        gc()
        expect_identical(
          ignore_attr = TRUE,
          tolerance = 1e-2,
          table(test_datamanager$datasets$data_labeled[sample$val]["labels"]) /
            sum(table(test_datamanager$datasets$data_labeled[sample$val]["labels"])),
          table(example_targets) / sum(table(example_targets))
        )
        gc()
        if (i <= test_datamanager$get_n_folds()) {
          expect_identical(
            tolerance = 1e-2,
            ignore_attr = TRUE,
            table(test_datamanager$datasets$data_labeled[sample$test]["labels"]) /
              sum(table(test_datamanager$datasets$data_labeled[sample$test]["labels"])),
            table(example_targets) / sum(table(example_targets))
          )
        }
        gc()
      })

      #----------------------------------------------------------------------------
      test_that(paste("DataManager - Synthetic Cases", method, "Fold:", i), {
        test_datamanager$set_state(iteration = i, step = NULL)
        test_datamanager$create_synthetic(trace = FALSE, inc_pseudo_data = FALSE)
        if (!is.null(test_datamanager$datasets$data_labeled_synthetic)) {
          synthetic_cases_per_seq <- table(
            extract_column_from_py_dataset(test_datamanager$datasets$data_labeled_synthetic, "length"),
            extract_column_from_py_dataset(test_datamanager$datasets$data_labeled_synthetic, "labels")
          )
          original_cases_per_seq <- table(
            extract_column_from_py_dataset(test_datamanager$get_dataset(), "length"),
            extract_column_from_py_dataset(test_datamanager$get_dataset(), "labels")
          )
          for (r in intersect(rownames(original_cases_per_seq), rownames(synthetic_cases_per_seq))) {
            for (c in intersect(colnames(original_cases_per_seq), colnames(synthetic_cases_per_seq))) {
              if (original_cases_per_seq[r, c] > 3) {
                expect_gte(
                  object = original_cases_per_seq[r, c] + synthetic_cases_per_seq[r, c],
                  expected = max(original_cases_per_seq[r, ]) - 2
                )
              }
            }
          }
        }
      })
      gc()
      #----------------------------------------------------------------------------
      test_that(paste("DataManager - Pseudo Data", "Fold:", i), {
        test_datamanager$add_replace_pseudo_data(
          inputs = data_embeddings$embeddings[1:10, , , drop = FALSE],
          labels = example_targets[1:10]
        )

        expect_equal(
          object = length(test_datamanager$datasets$data_labeled_pseudo),
          expected = 10
        )
      })
      gc()
      #----------------------------------------------------------------------------
      test_that(paste("DataManager - get_dataset()", "Fold:", i), {
        data_test <- test_datamanager$get_dataset(
          inc_labeled = TRUE,
          inc_unlabeled = FALSE,
          inc_synthetic = TRUE,
          inc_pseudo_data = FALSE
        )
        number_of_cases <- sum(table(extract_column_from_py_dataset(data_test, "length")))
        true_number_of_cases <- length(test_datamanager$samples[[i]]$train) +
          length(test_datamanager$datasets$data_labeled_synthetic)
        expect_equal(number_of_cases, true_number_of_cases)

        data_test <- test_datamanager$get_dataset(
          inc_labeled = TRUE,
          inc_unlabeled = FALSE,
          inc_synthetic = TRUE,
          inc_pseudo_data = TRUE
        )
        number_of_cases <- sum(table(extract_column_from_py_dataset(data_test, "length")))
        true_number_of_cases <- length(test_datamanager$samples[[i]]$train) +
          length(test_datamanager$datasets$data_labeled_synthetic) +
          length(test_datamanager$datasets$data_labeled_pseudo)
        expect_equal(number_of_cases, true_number_of_cases)

        data_test <- test_datamanager$get_dataset(
          inc_labeled = FALSE,
          inc_unlabeled = FALSE,
          inc_synthetic = TRUE,
          inc_pseudo_data = TRUE
        )
        number_of_cases <- sum(table(extract_column_from_py_dataset(data_test, "length")))
        true_number_of_cases <- length(test_datamanager$datasets$data_labeled_synthetic) +
          length(test_datamanager$datasets$data_labeled_pseudo)
        expect_equal(number_of_cases, true_number_of_cases)

        data_test <- test_datamanager$get_dataset(
          inc_labeled = FALSE,
          inc_unlabeled = FALSE,
          inc_synthetic = TRUE,
          inc_pseudo_data = FALSE
        )
        number_of_cases <- sum(table(extract_column_from_py_dataset(data_test, "length")))
        true_number_of_cases <- length(test_datamanager$datasets$data_labeled_synthetic)
        expect_equal(number_of_cases, true_number_of_cases)


        data_test <- test_datamanager$get_dataset(
          inc_labeled = FALSE,
          inc_unlabeled = FALSE,
          inc_synthetic = FALSE,
          inc_pseudo_data = TRUE
        )
        number_of_cases <- sum(table(extract_column_from_py_dataset(data_test, "length")))
        true_number_of_cases <- length(test_datamanager$datasets$data_labeled_pseudo)
        expect_equal(number_of_cases, true_number_of_cases)

        data_test <- test_datamanager$get_dataset(
          inc_labeled = FALSE,
          inc_unlabeled = TRUE,
          inc_synthetic = FALSE,
          inc_pseudo_data = FALSE
        )
        number_of_cases <- sum(table(extract_column_from_py_dataset(data_test, "length")))
        true_number_of_cases <- length(test_datamanager$datasets$data_unlabeled)
        expect_equal(number_of_cases, true_number_of_cases)
      })
      gc()
    }
  }
}

# Monitor test time
monitor_test_time_on_CI(
  start_time = test_time_start,
  test_name = "03_04_DataManager"
)
