# This file is part of the R package "aifeducation".
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License version 3 as published by
# the Free Software Foundation.
#
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>

#' @title Data manager for classification tasks
#'
#' @description Abstract class for managing the data and samples during training a classifier. DataManagerClassifier is
#'   used with all classifiers based on text embeddings.
#'
#' @return Objects of this class are used for ensuring the correct data management for training different types of
#'   classifiers. They are also used for data augmentation by creating synthetic cases with different
#'   techniques.
#' @family R6 Classes for Developers
#' @export
DataManagerClassifier <- R6::R6Class(
  classname = "DataManagerClassifier",
  public = list(
    #' @field config ('list')\cr
    #'   Field for storing configuration of the [DataManagerClassifier].
    config = NULL,

    #' @field state ('list')\cr
    #'   Field for storing the current state of the [DataManagerClassifier].
    state = list(
      iteration = NULL,
      step = NULL
    ),

    #' @field datasets ('list')\cr
    #'   Field for storing the data sets used during training. All elements of the list are data sets of class
    #'   `datasets.arrow_dataset.Dataset`. The following data sets are available:
    #'
    #' * data_labeled: all cases which have a label.
    #' * data_unlabeled: all cases which have no label.
    #' * data_labeled_synthetic: all synthetic cases with their corresponding labels.
    #' * data_labeled_pseudo: subset of data_unlabeled if pseudo labels were estimated by a classifier.
    #'
    datasets = NULL,

    #' @field name_idx ('named vector')\cr
    #'   Field for storing the pairs of indexes and names of every case. The pairs for labeled and unlabeled data are
    #'   separated.
    name_idx = NULL,

    #' @field samples ('list')\cr
    #'   Field for storing the assignment of every cases to a train, validation or test data set depending on the
    #'   concrete fold. Only the indexes and not the names are stored. In addition, the list contains the assignment for
    #'   the final training which excludes a test data set. If the [DataManagerClassifier] uses `i` folds the sample for
    #'   the final training can be requested with `i+1`.
    samples = NULL,

    #' @description Creating a new instance of this class. The cases are checked and cleaned before the samples are
    #'   created:
    #'
    #'   * An id that occurs several times with different text embeddings or with different labels raises an error.
    #'   * An id that occurs several times with identical text embeddings and the same label is used once.
    #'   * Cases with a label that is not part of `class_levels` are excluded with a warning.
    #'   * Cases with identical text embeddings but different ids represent the same text. If all labeled cases of
    #'     such a group have the same label, only the first labeled case is used. If they have different labels, all
    #'     cases of the group are excluded with a warning. If the group contains only unlabeled cases, only the first
    #'     case is used. Unlabeled cases with the same text embeddings as a labeled case are not used. Thus, the same
    #'     text cannot be part of the training and the test data of a fold and does not get a pseudo label.
    #'
    #'   If `trace = TRUE` a message reports the number of cases and the number of cases taken over.
    #' @param data_embeddings `r get_param_doc_desc("data_embeddings")`
    #' @param data_targets `r get_param_doc_desc("data_targets")`
    #' @param folds `r get_param_doc_desc("folds")`
    #' @param val_size `r get_param_doc_desc("val_size")`
    #' @param class_levels `r get_param_doc_desc("class_levels")`
    #' @param sc_methods `r get_param_doc_desc("sc_methods")`
    #' @param sc_min_k `r get_param_doc_desc("sc_min_k")`
    #' @param sc_max_k `r get_param_doc_desc("sc_max_k")`
    #' @param trace `r get_param_doc_desc("trace")`
    #' @param n_cores `r get_param_doc_desc("n_cores")`
    #' @param pad_value `r get_param_doc_desc("pad_value")`
    #' @return Method returns an initialized object of class [DataManagerClassifier].
    initialize = function(data_embeddings,
                          data_targets,
                          class_levels,
                          folds = 5L,
                          val_size = 0.25,
                          pad_value = -100L,
                          sc_methods = "knnor",
                          sc_min_k = 1L,
                          sc_max_k = 10L,
                          trace = TRUE,
                          n_cores = auto_n_cores()) {
      # Checking Prerequisites---------------------------------------------------
      check_all_args(get_called_args(n = 1L))

      # Create Dataset-------------------------------------------------------
      private$prepare_datasets(
        data_embeddings = data_embeddings,
        data_targets = data_targets,
        class_levels = class_levels,
        trace = trace
      )

      # Create indices name mapping for labeled and unlabeled data--------------
      private$create_indices_name_map()

      # Check for valid number of folds------------------------------------------
      fin_k_folds <- private$check_and_calculate_number_folds(folds, class_levels = class_levels)

      # Saving Configuration-----------------------------------------------------
      self$config$n_folds <- fin_k_folds
      self$config$val_size <- val_size
      self$config$class_levels <- class_levels
      self$config$n_classes <- length(class_levels)
      self$config$features <- data_embeddings$get_features()
      self$config$times <- data_embeddings$get_times()
      self$config$sc$methods <- sc_methods
      self$config$sc$max_k <- sc_max_k
      self$config$sc$min_k <- sc_min_k
      self$config$n_cores <- n_cores
      self$config$pad_value <- pad_value

      # create folds
      private$create_folds()

      # create sample for final training
      private$create_final_sample()
    },

    #' @description Method for requesting the configuration of the [DataManagerClassifier].
    #' @return Returns a `list` storing the configuration of the [DataManagerClassifier].
    get_config = function() {
      return(self$config)
    },

    #' @description Method for requesting the complete labeled data set.
    #' @return Returns an object of class `datasets.arrow_dataset.Dataset` containing all cases with labels.
    get_labeled_data = function() {
      return(private$numpy_view(self$datasets$data_labeled))
    },

    #' @description Method for requesting the complete unlabeled data set.
    #' @return Returns an object of class `datasets.arrow_dataset.Dataset` containing all cases without labels.
    get_unlabeled_data = function() {
      return(private$numpy_view(self$datasets$data_unlabeled))
    },

    #' @description Method for requesting the assignments to train, validation, and test data sets for every fold and
    #'   the final training.
    #' @return Returns a `list` storing the assignments to a train, validation, and test data set for every fold. In the
    #'   case of the sample for the final training the test data set is always empty (`NULL`).
    get_samples = function() {
      return(self$samples)
    },

    #' @description Method for setting the current state of the [DataManagerClassifier].
    #' @param iteration `int` determining the current iteration of the training. That is iteration determines the fold
    #'   to use for training, validation, and testing. If *i* is the number of fold *i+1* request the sample for the
    #'   final training. For requesting the sample for the final training iteration can take a string `"final"`.
    #' @param step `int` determining the step for estimating and using pseudo labels during training. Only relevant if
    #'   training is requested with pseudo labels.
    #' @return Method does not return anything. It is used for setting the internal state of the DataManager.
    set_state = function(iteration, step = NULL) {
      check_type(object = step, object_name = "step", type = "int", min = 1L, max = Inf, allow_NULL = TRUE, allowed_values = NULL)

      if (!is.numeric(iteration)) {
        if (iteration == "final") {
          iteration <- self$config$n_folds + 1L
        } else {
          stop(
            iteration,
            " is not a valid input for iteration"
          )
        }
      }

      self$state$iteration <- iteration
      self$state$step <- step
    },

    #' @description Method for requesting the number of folds the [DataManagerClassifier] can use with the current data.
    #' @return Returns the number of folds the [DataManagerClassifier] uses.
    get_n_folds = function() {
      return(self$config$n_folds)
    },

    #' @description Method for requesting the number of classes.
    #' @return Returns the number classes.
    get_n_classes = function() {
      return(self$config$n_classes)
    },

    #' @description Method for requesting descriptive sample statistics.
    #' @return Returns a table describing the absolute frequencies of the labeled and unlabeled data. The rows contain
    #'   the length of the sequences while the columns contain the labels.
    get_statistics = function() {
      if (!is.null(self$datasets)) {
        if (!is.null(self$datasets$data_labeled)) {
          length_labeled <- extract_column_from_py_dataset(self$datasets$data_labeled, "length")
          labels_labeled <- private$labeled_labels

          if (!is.null(self$datasets$data_unlabeled)) {
            length_unlabeled <- extract_column_from_py_dataset(self$datasets$data_unlabeled, "length")
            labels_unlabeled <- rep(NA, times = length(length_unlabeled))
          } else {
            length_unlabeled <- NULL
            labels_unlabeled <- NULL
          }

          statistics <- table(c(length_labeled, length_unlabeled),
            c(labels_labeled, labels_unlabeled),
            useNA = "ifany"
          )
          return(statistics)
        } else {
          stop("Labeled data not set.")
        }
      } else {
        stop("Data not set.")
      }
    },

    #' @description Method for checking if the dataset contains cases without labels.
    #' @return Returns `TRUE` if the dataset contains cases without labels. Returns `FALSE`
    #' if all cases have labels.
    contains_unlabeled_data = function() {
      if (is.null(self$datasets$data_unlabeled)) {
        return(FALSE)
      } else {
        if (self$datasets$data_unlabeled$num_rows > 0L) {
          return(TRUE)
        } else {
          return(FALSE)
        }
      }
    },

    #' @description Method for requesting a data set for training depending in the current state of the
    #'   DataManagerClassifier.
    #' @param inc_labeled `bool` If `TRUE` the data set includes all cases which have labels.
    #' @param inc_unlabeled `bool` If `TRUE` the data set includes all cases which have no labels.
    #' @param inc_synthetic `bool` If `TRUE` the data set includes all synthetic cases with their corresponding labels.
    #' @param inc_pseudo_data `bool` If `TRUE` the data set includes all cases which have pseudo labels.
    #' @return Returns an object of class `datasets.arrow_dataset.Dataset` containing the requested kind of data along
    #'   with all requested transformations for training. Please note that this method returns a data sets that is
    #'   designed for training only. The corresponding validation data set is requested with `get_val_dataset` and the
    #'   corresponding test data set with `get_test_dataset`.
    get_dataset = function(inc_labeled = TRUE,
                           inc_unlabeled = FALSE,
                           inc_synthetic = FALSE,
                           inc_pseudo_data = FALSE) {
      # Checks
      check_type(object = inc_labeled, type = "bool", FALSE)
      check_type(object = inc_unlabeled, type = "bool", FALSE)
      check_type(object = inc_synthetic, type = "bool", FALSE)
      check_type(object = inc_pseudo_data, type = "bool", FALSE)

      tmp_data <- NULL

      requested_datasets <- list()

      # The returned data sets are views with the numpy format. The format of the stored
      # data sets is not changed.
      if (inc_labeled) {
        requested_datasets[length(requested_datasets) + 1L] <- list(private$select_labeled(
          self$samples[[self$state$iteration]]$train
        ))
      }

      if (inc_synthetic) {
        if (!is.null(self$datasets$data_labeled_synthetic)) {
          requested_datasets[length(requested_datasets) + 1L] <- list(
            private$numpy_view(self$datasets$data_labeled_synthetic)
          )
        }
      }

      if (inc_pseudo_data) {
        if (!is.null(self$datasets$data_labeled_pseudo)) {
          requested_datasets[length(requested_datasets) + 1L] <- list(
            private$numpy_view(self$datasets$data_labeled_pseudo)
          )
        }
      }
      if (inc_unlabeled) {
        if (!is.null(self$datasets$data_unlabeled)) {
          requested_datasets[length(requested_datasets) + 1L] <- list(
            private$numpy_view(self$datasets$data_unlabeled)
          )
        }
      }


      if (length(requested_datasets) < 1L) {
        tmp_data <- NULL
      } else if (length(requested_datasets) == 1L) {
        tmp_data <- requested_datasets[[1L]]
      } else {
        tmp_data <- datasets$concatenate_datasets(dsets = requested_datasets, axis = 0L)
      }
      return(tmp_data)
    },

    #' @description Method for requesting a data set for validation depending in the current state of the
    #'   [DataManagerClassifier].
    #' @return Returns an object of class `datasets.arrow_dataset.Dataset` containing the requested kind of data along
    #'   with all requested transformations for validation. The corresponding data set for training can be requested
    #'   with `get_dataset` and the corresponding data set for testing with `get_test_dataset`.
    get_val_dataset = function() {
      return(private$select_labeled(self$samples[[self$state$iteration]]$val))
    },

    #' @description Method for requesting a data set for testing depending in the current state of the
    #'   DataManagerClassifier.
    #' @return Returns an object of class `datasets.arrow_dataset.Dataset` containing the requested kind of data along
    #'   with all requested transformations for validation. The corresponding data set for training can be requested
    #'   with `get_dataset` and the corresponding data set for validation with `get_val_dataset`.
    get_test_dataset = function() {
      if (self$state$iteration <= self$get_n_folds()) {
        return(private$select_labeled(self$samples[[self$state$iteration]]$test))
      } else {
        return(NULL)
      }
    },

    #' @description Method for generating synthetic data used during training. The process uses all labeled data
    #'   belonging to the current state of the DataManagerClassifier. The synthetic cases are generated separately for
    #'   every sequence length. Within every sequence length, the classes are filled up to the frequency of the most
    #'   frequent class of this sequence length. Classes with at most four cases of a sequence length get no synthetic
    #'   cases for this sequence length. The classes are balanced only within the training data of the current fold
    #'   (and the cases with pseudo labels if requested). Synthetic cases whose chunks all consist of padding are
    #'   removed. Thus, the distribution of the classes across all cases can remain imbalanced. See
    #'   [get_synthetic_cases_from_matrix] for the exact conditions.
    #' @param  trace `bool` If `TRUE` information on the process are printed to the console.
    #' @param inc_pseudo_data `bool` If `TRUE` data with pseudo labels are used in addition to the labeled data for
    #'   generating synthetic cases.
    #' @return This method does nothing return. It generates a new data set for synthetic cases which are stored as an
    #'   object of class `datasets.arrow_dataset.Dataset` in the field `datasets$data_labeled_synthetic`. Please note
    #'   that a call of this method will override an existing data set in the corresponding field.
    create_synthetic = function(trace = TRUE,
                                inc_pseudo_data = FALSE) {
      # checks
      check_type(object = trace, type = "bool", FALSE)
      check_type(object = inc_pseudo_data, type = "bool", FALSE)

      # Print status message to console
      if (trace) {
        if (self$state$iteration <= self$config$n_folds) {
          message(
            get_time_stamp(),
            " | ", "Iteration ", self$state$iteration, " from ", self$config$n_folds,
            " | ", "Generating synthetic cases"
          )
        } else {
          message(
            get_time_stamp(),
            " | ", "Final training",
            " | ", "Generating synthetic cases"
          )
        }
      }

      tmp_data <- self$get_dataset(
        inc_labeled = TRUE,
        inc_unlabeled = FALSE,
        inc_synthetic = FALSE,
        inc_pseudo_data = inc_pseudo_data
      )

      # Set up parallel processing. The cluster is reused for all folds and steps.
      requireNamespace(package = "foreach", quietly = TRUE)
      doParallel::registerDoParallel(private$get_cluster())

      # An interrupted or failed computation can leave results on the connections
      # to the workers. In this case the cluster is stopped and created again on the next call.
      completed <- FALSE
      on.exit(
        if (!completed) {
          private$stop_cluster()
        },
        add = TRUE
      )

      # Create Synthetic Cases
      syn_cases <- get_synthetic_cases_from_matrix(
        matrix_form = aife$HF$py_functions$get_matrix_form(
          dataset = tmp_data,
          times = as.integer(self$config$times),
          features = as.integer(self$config$features)
        ),
        target = extract_column_from_py_dataset(tmp_data, "labels"),
        sequence_length = extract_column_from_py_dataset(tmp_data, "length"),
        method = self$config$sc$methods,
        min_k = self$config$sc$min_k,
        max_k = self$config$sc$max_k,
        times = self$config$times,
        features = self$config$features,
        pad_value = self$config$pad_value
      )

      completed <- TRUE

      # Post-process synthetic cases
      embeddings_syntehtic <- syn_cases$syntetic_embeddings
      targets_synthetic <- as.integer(as.character(syn_cases$syntetic_targets))

      # Check if cases with zero length are included
      seq_length <- get_n_chunks(
        text_embeddings = embeddings_syntehtic,
        features = self$config$features,
        times = self$config$times,
        pad_value = self$config$pad_value
      )
      idx_non_zero_length <- which(x = (seq_length > 0L))

      # exclude cases with zero length. The array is only copied if cases are removed.
      if (length(idx_non_zero_length) < length(seq_length)) {
        embeddings_syntehtic <- embeddings_syntehtic[idx_non_zero_length, , , drop = FALSE]
        targets_synthetic <- targets_synthetic[idx_non_zero_length]
        seq_length <- seq_length[idx_non_zero_length]
      }

      if (dim(embeddings_syntehtic)[1L] > 0L) {
        # Add or replace current dataset for synthetic cases. The column types are the same as
        # for the labeled data (input as Array2D with float32). A single case is possible.
        self$datasets$data_labeled_synthetic <- create_embeddings_py_dataset(
          embeddings = embeddings_syntehtic,
          length = seq_length,
          labels = targets_synthetic
        )
      } else {
        self$datasets$data_labeled_synthetic <- NULL
      }

      if (trace) {
        if (self$state$iteration <= self$config$n_folds) {
          message(
            get_time_stamp(),
            " | ", "Iteration ", self$state$iteration, " from ", self$config$n_folds,
            " | ", "Generating synthetic cases done"
          )
        } else {
          message(
            get_time_stamp(),
            " | ", "Final training",
            " | ", "Generating synthetic cases done"
          )
        }
      }
    },

    #' @description Method for adding data with pseudo labels generated by a classifier
    #' @param inputs `array` with the dimensions cases, times and features representing the input data. The row names
    #'   must contain the ids of the cases. Named labels must be in the same order.
    #' @param labels `factor` containing the corresponding pseudo labels.
    #' @return This method does nothing return. It generates a new data set for synthetic cases which are stored as an
    #'   object of class `datasets.arrow_dataset.Dataset` in the field `datasets$data_labeled_pseudo`. Please note that
    #'   a call of this method will override an existing data set in the corresponding field.
    add_replace_pseudo_data = function(inputs,
                                       labels) {
      # checks
      check_class(object = inputs, classes = c("array", "matrix"), allow_NULL = FALSE)
      check_class(object = labels, classes = "factor", allow_NULL = FALSE)

      private$check_labels(labels)

      # The inputs must be an array with the dimensions cases, times and features.
      # A matrix is the result of dropping the first dimension for a single case.
      if (length(dim(inputs)) != 3L) {
        stop(
          "inputs must be an array with three dimensions (cases, times, features). ",
          "Provided dimensions: ", paste(dim(inputs), collapse = ", "), "."
        )
      }
      if (dim(inputs)[2L] != self$config$times || dim(inputs)[3L] != self$config$features) {
        stop(
          "inputs must have ", self$config$times, " times and ", self$config$features, " features. ",
          "Provided: ", dim(inputs)[2L], " times and ", dim(inputs)[3L], " features."
        )
      }
      if (dim(inputs)[1L] != length(labels)) {
        stop(
          "The number of cases in inputs (", dim(inputs)[1L], ") is not equal to the number of labels (",
          length(labels), ")."
        )
      }

      # Without cases there is no data set for pseudo data
      if (length(labels) == 0L) {
        self$datasets$data_labeled_pseudo <- NULL
        return(invisible(NULL))
      }

      # The ids are taken from the inputs and the labels are used by position.
      # Named labels must therefore have the same order as the inputs.
      if (is.null(rownames(inputs))) {
        stop("inputs must have row names containing the ids of the cases.")
      }
      if (!is.null(names(labels)) && !identical(names(labels), rownames(inputs))) {
        stop("The names of labels must be identical to the row names of inputs and in the same order.")
      }

      # Add or replace current dataset for pseudo data. The column types are the same as
      # for the labeled data (input as Array2D with float32). A single case is possible.
      self$datasets$data_labeled_pseudo <- create_embeddings_py_dataset(
        embeddings = inputs,
        length = get_n_chunks(
          text_embeddings = inputs,
          features = self$config$features,
          times = self$config$times,
          pad_value = self$config$pad_value
        ),
        labels = as.integer(labels) - 1L
      )
    },
    #---------------------------------------------------------------------------
    #' @description Method for requesting the minimal number of cases over all folds
    #' and over training and validation. Test data is excluded.
    #' @return Returns an integer.
    get_min_n = function() {
      # Number of cases of the train and validation samples (the first two elements of every sample)
      n_vector <- unlist(lapply(self$get_samples(), function(sample) {
        train_val <- sample[seq_len(min(2L, length(sample)))]
        lengths(Filter(Negate(is.null), train_val))
      }))
      return(min(n_vector, na.rm = TRUE))
    }
    #-----------------------------------------------------------------------------
  ),
  private = list(
    labeled_ids = NULL,
    labeled_labels = NULL,
    unlabeled_ids = NULL,
    cluster = NULL,
    finalize = function() {
      private$stop_cluster()
      gc()
    },
    # Returns the cluster for parallel processing. The cluster is created on the first request.
    get_cluster = function() {
      if (is.null(private$cluster)) {
        private$cluster <- parallel::makeCluster(self$config$n_cores)
      }
      return(private$cluster)
    },
    stop_cluster = function() {
      if (!is.null(private$cluster)) {
        try(parallel::stopCluster(private$cluster), silent = TRUE)
        private$cluster <- NULL
      }
    },
    prepare_datasets = function(data_embeddings, data_targets, class_levels, trace) {
      if (inherits(data_embeddings, "EmbeddedText")) {
        data_set_embeddings <- data_embeddings$convert_to_LargeDataSetForTextEmbeddings()
        data_set_embeddings <- data_set_embeddings$get_dataset()
      } else {
        data_set_embeddings <- data_embeddings$get_dataset()
      }

      n_init_cases <- data_set_embeddings$num_rows
      ids <- as.character(extract_column_from_py_dataset(data_set_embeddings, "id"))

      # An id may occur several times only with identical embeddings. Otherwise it is not clear
      # which embeddings belong to the label of the id.
      conflicting_ids <- get_ids_with_different_embeddings(
        py_datasets = list(data_set_embeddings),
        ids_list = list(ids)
      )
      if (length(conflicting_ids) > 0L) {
        stop_ids_with_different_embeddings(conflicting_ids)
      }

      # An id may occur several times in the labels only with the same label. Otherwise it is not
      # clear which label belongs to the case.
      target_values <- as.character(data_targets)
      target_names <- names(data_targets)
      if (anyDuplicated(target_names) > 0L) {
        duplicated_names <- unique(target_names[duplicated(target_names)])
        rows <- which(target_names %in% duplicated_names)
        n_labels <- tapply(
          ifelse(is.na(target_values[rows]), "<NA>", target_values[rows]),
          target_names[rows],
          function(x) length(unique(x))
        )
        conflicting_names <- names(n_labels)[n_labels > 1L]
        if (length(conflicting_names) > 0L) {
          stop(
            length(conflicting_names), " id(s) occur several times with different labels. ",
            "It is not clear which label belongs to these ids. Please provide unique ids: ",
            paste(utils::head(conflicting_names, 10L), collapse = ", "),
            if (length(conflicting_names) > 10L) ", ..." else "",
            call. = FALSE
          )
        }
      }

      # Convert labels to the zero based index of the class levels. A label that is not
      # part of the class levels is invalid. These cases are neither labeled nor unlabeled.
      # Otherwise they would be used as unlabeled data and could get pseudo labels.
      target_codes <- match(target_values, class_levels) - 1L
      is_invalid <- !is.na(target_values) & is.na(target_codes)
      is_valid <- !is.na(target_codes)

      data_targets <- target_codes[is_valid]
      names(data_targets) <- target_names[is_valid]
      invalid_ids <- setdiff(target_names[is_invalid], names(data_targets))

      # Label for every row of the data set. NA for cases without label.
      class_vector <- unname(data_targets[match(ids, names(data_targets))])

      # Cases with an invalid label are excluded
      is_excluded <- ids %in% invalid_ids
      if (any(is_excluded)) {
        excluded_ids <- unique(ids[is_excluded])
        warning(
          length(excluded_ids), " case(s) have a label which is not part of the class levels (",
          paste(class_levels, collapse = ", "), "). These cases are excluded: ",
          paste(utils::head(excluded_ids, 10L), collapse = ", "),
          if (length(excluded_ids) > 10L) ", ..." else "",
          call. = FALSE
        )
      }

      # Add labels to the data set before any selection. A data set without an indices mapping
      # only appends the new column. After a selection add_column would copy the whole data set.
      # Labels are stored as int64. Cases without a label are null.
      labels_values <- class_vector
      labels_values[is.na(labels_values)] <- 0L
      labels_column <- pyarrow$array(
        reticulate::np_array(labels_values, dtype = "int64"),
        mask = reticulate::np_array(is.na(class_vector))
      )
      data_set_embeddings <- data_set_embeddings$add_column("labels", labels_column)

      # Reduce to unique ids (first occurrence). The embeddings of these duplicates are identical.
      is_unique <- !duplicated(ids)
      is_candidate <- is_unique & !is_excluded

      # Cases with identical embeddings but different ids represent the same text. Otherwise the
      # same text could be part of the training and the test data of a fold.
      duplicates <- private$find_duplicated_embeddings(
        data_set_embeddings = data_set_embeddings,
        rows = which(is_candidate),
        labels = class_vector[is_candidate]
      )
      is_removed <- seq_along(ids) %in% duplicates$removed_rows

      if (length(duplicates$conflicting_rows) > 0L) {
        conflicting_ids <- ids[duplicates$conflicting_rows]
        warning(
          length(conflicting_ids), " case(s) have identical text embeddings but different labels. ",
          "These cases and the unlabeled cases with the same text embeddings are excluded: ",
          paste(utils::head(conflicting_ids, 10L), collapse = ", "),
          if (length(conflicting_ids) > 10L) ", ..." else "",
          call. = FALSE
        )
      }

      # Indices for the labeled-unlabeled split. Both are realized with a single selection per subset.
      indices_unlabeled <- which(is_candidate & !is_removed & is.na(class_vector)) - 1L
      indices_labeled <- which(is_candidate & !is_removed & !is.na(class_vector)) - 1L

      # Split data
      self$datasets$data_labeled <- data_set_embeddings$select(as.integer(indices_labeled))
      if (length(indices_unlabeled) != 0L) {
        self$datasets$data_unlabeled <- data_set_embeddings$select(as.integer(indices_unlabeled))
      } else {
        self$datasets$data_unlabeled <- NULL
      }

      # Keep ids and labels in the order of the data sets. This avoids reading these columns
      # again from the data sets.
      private$labeled_ids <- ids[indices_labeled + 1L]
      private$labeled_labels <- class_vector[indices_labeled + 1L]
      if (length(indices_unlabeled) != 0L) {
        private$unlabeled_ids <- ids[indices_unlabeled + 1L]
      } else {
        private$unlabeled_ids <- NULL
      }


      # Report numbers
      if (trace) {
        n_labeled <- sum(is_candidate & !is.na(class_vector))
        n_unlabeled <- sum(is_candidate & is.na(class_vector))
        message(
          get_time_stamp(),
          " Cases: ", n_init_cases,
          " | Labeled: ", n_labeled,
          " | Unlabeled: ", n_unlabeled,
          " | Duplicated ids: ", sum(!is_unique),
          " | Invalid labels: ", sum(is_unique & is_excluded)
        )
        message(
          get_time_stamp(),
          " Removed cases with identical text embeddings: ",
          duplicates$n_labeled_duplicates, " labeled (same label), ",
          length(duplicates$conflicting_rows), " labeled (different labels, ",
          duplicates$n_conflicting_groups, " group(s)), ",
          duplicates$n_unlabeled_duplicates, " unlabeled"
        )
        message(
          get_time_stamp(),
          " Cases taken over: ", length(indices_labeled), " labeled, ",
          length(indices_unlabeled), " unlabeled"
        )
      }
    },
    #--------------------------------------------------------------------------
    # Searches for cases with identical text embeddings. rows are the one based rows of the data set
    # that are considered. labels contains the label of every row (NA for unlabeled cases).
    # For every group of cases with identical embeddings:
    # * One label: the first labeled case is kept. All other cases are removed.
    # * Different labels: all cases are removed.
    # * Only unlabeled cases: the first case is kept. All other cases are removed.
    # Returns a list with the one based rows to remove, the rows of labeled cases with conflicting labels,
    # and the numbers of removed cases.
    find_duplicated_embeddings = function(data_set_embeddings, rows, labels) {
      results <- list(
        removed_rows = integer(0L),
        conflicting_rows = integer(0L),
        n_labeled_duplicates = 0L,
        n_unlabeled_duplicates = 0L,
        n_conflicting_groups = 0L
      )
      if (length(rows) < 2L) {
        return(results)
      }

      hashes <- get_embedding_hashes(data_set_embeddings, indices = rows - 1L)
      if (!anyDuplicated(hashes)) {
        return(results)
      }
      # Positions of the cases of every group with more than one case in the order of the rows
      groups <- split(seq_along(hashes), hashes)
      groups <- groups[lengths(groups) > 1L]

      for (in_group in groups) {
        group_rows <- rows[in_group]
        # Equal hashes are checked for identical embeddings. Cases are never removed because of a
        # collision of the hashes.
        if (!are_embeddings_identical(data_set_embeddings, group_rows - 1L)) {
          next
        }
        group_labels <- labels[in_group]
        is_labeled <- !is.na(group_labels)

        if (!any(is_labeled)) {
          # Only unlabeled cases. The first case is kept.
          removed <- group_rows[-1L]
          results$n_unlabeled_duplicates <- results$n_unlabeled_duplicates + length(removed)
        } else if (length(unique(group_labels[is_labeled])) == 1L) {
          # One label. The first labeled case is kept.
          kept <- group_rows[is_labeled][1L]
          removed <- setdiff(group_rows, kept)
          results$n_labeled_duplicates <- results$n_labeled_duplicates + sum(is_labeled) - 1L
          results$n_unlabeled_duplicates <- results$n_unlabeled_duplicates + sum(!is_labeled)
        } else {
          # Different labels. All cases are removed.
          removed <- group_rows
          results$conflicting_rows <- c(results$conflicting_rows, group_rows[is_labeled])
          results$n_conflicting_groups <- results$n_conflicting_groups + 1L
          results$n_unlabeled_duplicates <- results$n_unlabeled_duplicates + sum(!is_labeled)
        }
        results$removed_rows <- c(results$removed_rows, removed)
      }
      return(results)
    },
    #--------------------------------------------------------------------------
    get_all_labels = function() {
      return(private$labeled_labels)
    },
    #--------------------------------------------------------------------------
    # Returns a view of the data set with the numpy format. The data set itself is not changed.
    # Hugging Face data sets do not copy their arrow tables for this view.
    numpy_view = function(dataset) {
      if (is.null(dataset)) {
        return(NULL)
      }
      return(dataset$with_format("numpy"))
    },
    # Selects cases of the labeled data by their zero based indices
    select_labeled = function(indices) {
      return(private$numpy_view(self$datasets$data_labeled)$select(as.integer(indices)))
    },
    #-------------------------------------------------------------------------
    check_and_calculate_number_folds = function(folds, class_levels) {
      sample_target <- private$get_all_labels()
      # Count every class level. A class without labeled cases has the frequency 0.
      freq_cat <- table(factor(sample_target, levels = seq_along(class_levels) - 1L))
      names(freq_cat) <- class_levels
      min_freq <- min(freq_cat)
      # With a single fold all cases are part of the test sample and no cases remain for training
      if (folds < 2L) {
        stop(
          "At least 2 folds are necessary for cross-validation. Requested number of folds: ", folds, "."
        )
      }
      if (min_freq < 6L) {
        too_small <- freq_cat[freq_cat < 6L]
        stop(
          "At least 6 cases are necessary for every category/class. ",
          "The following categories/classes have fewer cases: ",
          paste0(names(too_small), " (", as.integer(too_small), ")", collapse = ", "), ". ",
          "Consider to remove these categories/classes."
        )
      } else {
        if (min_freq / folds < 4L) {
          # At least 2 folds are used. For 6 or 7 cases in the smallest category the
          # folds contain fewer than 4 cases of this category.
          fin_k_folds <- max(2L, as.integer(floor(min_freq / 4L)))
          if (fin_k_folds != folds) {
            message(
              "Frequency of the smallest category/label is not sufficent to ensure ",
              "at least 4 cases per fold. Adjusting number of folds from ",
              folds, " to ", fin_k_folds, "."
            )
          }
        } else {
          fin_k_folds <- folds
        }
      }
      return(fin_k_folds)
    },
    #--------------------------------------------------------------------------
    create_indices_name_map = function() {
      self$name_idx$labeled_data <- seq.int(from = 0L, to = length(private$labeled_ids) - 1L)
      names(self$name_idx$labeled_data) <- private$labeled_ids

      if (!is.null(self$datasets$data_unlabeled)) {
        self$name_idx$unlabeled_data <- seq.int(from = 0L, to = length(private$unlabeled_ids) - 1L)
        names(self$name_idx$unlabeled_data) <- private$unlabeled_ids
      } else {
        self$name_idx$unlabeled_data <- NULL
      }
    },
    #-----------------------------------------------------------------------------
    #' title Create cross-validation samples
    #' description Function creates cross-validation samples and ensures that the relative frequency for every
    #'   category/label within a fold equals the relative frequency of the category/label within the initial data.
    #'
    #' param target Named 'factor' containing the relevant labels/categories. Missing cases should be declared with 'NA'.
    #' param k_folds 'int' number of folds.
    #'
    #' return Return a 'list' with the following components:
    #'   * 'val_sample': 'vector' of 'strings' containing the names of cases of the validation sample.
    #'   * 'train_sample': 'vector' of 'strings' containing the names of cases of the train sample.
    #'   * 'n_folds': int' Number of realized folds.
    #'   * 'unlabeled_cases': 'vector' of 'strings' containing the names of the unlabeled cases.
    #'
    #' note The parameter 'target' allows cases with missing categories/labels. These should be declared with 'NA'. All
    #'   these cases are ignored for creating the different folds. Their names are saved within the component
    #'   'unlabeled_cases'. These cases can be used for Pseudo Labeling.
    get_folds = function(target,
                         k_folds) {
      sample_target <- na.omit(target)
      freq_cat <- table(sample_target)
      categories <- names(freq_cat)
      min_freq <- min(freq_cat)


      assignments_per_category <- lapply(categories, function(cat) {
        focused_targets <- sample_target[sample_target == cat]
        n_cases <- length(focused_targets)

        # Distribute the cases as equally as possible. The first folds lose one case
        # if the cases cannot be distributed equally.
        cases_per_fold <- rep(ceiling(n_cases / k_folds), times = k_folds)
        delta <- sum(cases_per_fold) - n_cases
        if (delta > 0L) {
          cases_per_fold <- cases_per_fold - tabulate(1L + (seq_len(delta) - 1L) %% k_folds, nbins = k_folds)
        }

        possible_assignments <- rep.int(x = seq_len(k_folds), times = cases_per_fold)
        assignments <- sample(
          x = possible_assignments,
          size = length(possible_assignments),
          replace = FALSE
        )
        names(assignments) <- names(focused_targets)
        return(assignments)
      })
      final_assignments <- unlist(assignments_per_category)

      val_sample <- lapply(seq_len(k_folds), function(i) {
        names(final_assignments)[final_assignments == i]
      })

      train_sample <- lapply(val_sample, function(val_cases) {
        setdiff(x = names(sample_target), y = val_cases)
      })

      unlabeled_cases <- setdiff(x = names(target), y = c(val_sample[[1L]], train_sample[[1L]]))

      results <- list(
        val_sample = val_sample,
        train_sample = train_sample,
        n_folds = k_folds,
        unlabeled_cases = unlabeled_cases
      )
      return(results)
    },
    create_folds = function() {
      # Create Train, Test, and Validation Samples--------------------------------
      # Check maximal number of folds, adjust, and create folds
      data_targets <- factor(x = private$labeled_labels)
      names(data_targets) <- private$labeled_ids

      folds <- private$get_folds(
        target = data_targets,
        k_folds = self$config$n_folds
      )

      self$samples <- NULL
      for (i in 1L:self$config$n_folds) {
        train_val_split <- get_train_test_split(
          embedding = NULL,
          target = data_targets[folds$train_sample[[i]]],
          val_size = self$config$val_size
        )

        fold <- list(
          train = self$name_idx$labeled_data[names(train_val_split$target_train)],
          val = self$name_idx$labeled_data[names(train_val_split$target_test)],
          test = self$name_idx$labeled_data[folds$val_sample[[i]]]
        )

        self$samples[i] <- list(fold)
      }
    },
    create_final_sample = function(data_targets) {
      data_targets <- factor(x = private$labeled_labels)
      names(data_targets) <- private$labeled_ids

      names_final_split <- get_stratified_train_test_split(
        targets = data_targets,
        val_size = self$config$val_size
      )
      final_split <- list(
        train = self$name_idx$labeled_data[names_final_split$train_sample],
        val = self$name_idx$labeled_data[names_final_split$test_sample],
        test = NULL
      )
      self$samples[length(self$samples) + 1L] <- list(final_split)
    },
    check_labels = function(labels) {
      if (!is.factor(labels)) {
        stop("labels must be an object of class factor.")
      } else {
        # Labels are stored as the zero based index of their level. Therefore the levels
        # must be identical in content and order.
        if (!identical(levels(labels), as.character(self$config$class_levels))) {
          stop(
            "Levels of the labels are not identical with the levels of the classifier. ",
            "Necessary levels: ", paste(self$config$class_levels, collapse = ", "), ". ",
            "Provided levels: ", paste(levels(labels), collapse = ", "), "."
          )
        }
      }
    }
  )
)
