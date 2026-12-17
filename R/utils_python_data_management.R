#' @title Convert data.frame to arrow data set
#' @description Function for converting a data.frame into a pyarrow data set.
#'
#' @param data_frame Object of class `data.frame`.
#' @return Returns the `data.frame` as a pyarrow data set of class `datasets.arrow_dataset.Dataset`.
#'
#' @family Utils Python Data Management Developers
#' @export
data.frame_to_py_dataset <- function(data_frame) {
  if (nrow(data_frame) == 1L) {
    # A single row is duplicated because vectors of length one are converted to scalars.
    # flatten_indices removes the indices mapping of the selection. Otherwise it would be
    # passed on to every data set this data set is concatenated with.
    data_frame <- rbind(data_frame, data_frame)
    data_list <- as.list(data_frame)
    data_dict <- reticulate::dict(data_list)
    dataset <- datasets$Dataset$from_dict(mapping = data_dict)
    dataset <- dataset$select(indices = list(0L))$flatten_indices()
  } else {
    data_list <- as.list(data_frame)
    data_dict <- reticulate::dict(data_list)
    dataset <- datasets$Dataset$from_dict(mapping = data_dict)
  }
  return(dataset)
}

#' @title Convert arrow data set to an arrow data set
#' @description Function for converting an arrow data set into a data set that can be used to store and process
#'   embeddings.
#'
#' @param py_dataset Object of class `datasets.arrow_dataset.Dataset`.
#' @return Returns the data set of class `datasets.arrow_dataset.Dataset` with only two columns ("id","input"). "id"
#'   stores the name of the cases while "input" stores the embeddings.
#'
#' @family Utils Python Data Management Developers
#' @export
py_dataset_to_embeddings <- function(py_dataset) {
  # The format of py_dataset is not changed. extract_column_from_py_dataset reads the column
  # with its own view.
  embeddings <- extract_column_from_py_dataset(py_dataset, "input")
  rownames(embeddings) <- as.character(extract_column_from_py_dataset(py_dataset, "id"))
  return(embeddings)
}

#' @title Convert R array for arrow data set
#' @description Function converts a R array into a numpy array that can be added to an arrow data set. The array should
#'   represent embeddings.
#'
#' @param r_array `array` representing embeddings.
#' @return Returns a numpy array.
#'
#' @family Utils Python Data Management Developers
#' @export
prepare_r_array_for_dataset <- function(r_array) {
  if (!is.null(r_array)) {
    # np_array keeps the shape (cases, times, features) and returns a C-contiguous array.
    # The data type stays float64 like the input column of all existing data sets.
    return(reticulate::np_array(r_array, dtype = "float64", order = "C"))
  } else {
    return(NULL)
  }
}

#' @title Create a data set of text embeddings
#' @description Function creates an arrow data set from an array of text embeddings. The column `"input"` stores the
#'   embeddings of every case as `Array2D` with the shape (times, features) and `float32`. All data sets of text
#'   embeddings use the same column types so that they can be concatenated.
#'
#' @param embeddings `array` with the dimensions cases, times and features. The row names must contain the ids of the
#'   cases.
#' @param length `vector` with the number of chunks of every case or `NULL`.
#' @param labels `vector` of zero based class indices or `NULL`.
#' @return Returns a data set of class `datasets.arrow_dataset.Dataset` with the columns `"id"`, `"input"` and, if
#'   requested, `"length"` and `"labels"`.
#'
#' @family Utils Python Data Management Developers
#' @keywords internal
#' @noRd
create_embeddings_py_dataset <- function(embeddings, length = NULL, labels = NULL) {
  if (length(dim(embeddings)) != 3L) {
    stop("embeddings must be an array with three dimensions (cases, times, features).")
  }
  if (is.null(rownames(embeddings))) {
    stop("embeddings must have row names containing the ids of the cases.")
  }
  # The conversion to float32 takes place in numpy. Vectors are passed as numpy arrays so that
  # a single case is not converted to a scalar.
  return(
    aife$CLSDatasets$create_embeddings_dataset(
      ids = reticulate::np_array(as.character(rownames(embeddings))),
      inputs = reticulate::np_array(embeddings, dtype = "float32", order = "C"),
      length = if (is.null(length)) NULL else reticulate::np_array(unname(length), dtype = "float64"),
      labels = if (is.null(labels)) NULL else reticulate::np_array(unname(as.integer(labels)), dtype = "int64")
    )
  )
}

#' @title Write text embeddings to an Arrow file
#' @description Function creates a writer for a [LargeDataSetForTextEmbeddings]. The writer stores the embeddings
#'   batch by batch in an Arrow file in the temporary directory of the package. The data set returned by the method
#'   `finalize()` of the writer is memory mapped.
#'
#' @param large_dataset Object of class [LargeDataSetForTextEmbeddings] that is already configured.
#' @return Returns a `list` with the functions `write(embeddings)` for adding an `array` of text embeddings and
#'   `finish()` for adding all written cases to `large_dataset`.
#'
#' @family Utils Python Data Management Developers
#' @keywords internal
#' @noRd
create_embeddings_writer <- function(large_dataset) {
  features <- large_dataset$get_features()
  times <- large_dataset$get_times()
  pad_value <- large_dataset$get_pad_value()
  writer <- aife$CLSDatasets$EmbeddingsDatasetWriter(
    path = file.path(create_and_get_tmp_dir(), paste0(generate_id(15L), ".arrow")),
    times = as.integer(times),
    features = as.integer(features)
  )
  return(
    list(
      write = function(embeddings) {
        writer$write(
          ids = reticulate::np_array(as.character(rownames(embeddings))),
          inputs = reticulate::np_array(embeddings, dtype = "float32", order = "C"),
          length = reticulate::np_array(
            unname(get_n_chunks(
              text_embeddings = embeddings,
              features = features,
              times = times,
              pad_value = pad_value
            )),
            dtype = "float64"
          )
        )
      },
      finish = function() {
        large_dataset$add_embeddings_from_py_dataset(writer$finalize())
      }
    )
  )
}

#' @title Assign cases to batches
#' @description Function groups cases into batches.
#'
#' @param number_rows `int` representing the number of cases or rows of a matrix or array.
#' @param batch_size `int` size of a batch.
#' @param zero_based `bool` If `TRUE` the indices of the cases within each batch are zero based. One based if `FALSE`.
#' @return Returns a `list` of batches. Each entry in the list contains a `vector` of `int` representing the cases
#'   belonging to that batch.
#'
#' @family Utils Python Data Management Developers
#' @export
get_batches_index <- function(number_rows, batch_size, zero_based = FALSE) {
  n_batches <- ceiling(number_rows / batch_size)
  index_list <- NULL
  for (i in 1L:n_batches) {
    min <- 1L + (i - 1L) * batch_size
    max <- min(batch_size + (i - 1L) * batch_size, number_rows)
    if (!zero_based) {
      index_list[i] <- list(seq.int(from = min, to = max, by = 1L))
    } else {
      index_list[i] <- list(seq.int(from = min, to = max, by = 1L) - 1L)
    }
  }
  return(index_list)
}

#' @title Reduce to unique cases
#' @description Function creates an arrow data set that contains only unique cases. That is, duplicates are removed.
#'
#' @param dataset_to_reduce Object of class `datasets.arrow_dataset.Dataset`.
#' @param column_name `string` Name of the column whose values should be unique.
#' @return Returns a data set of class `datasets.arrow_dataset.Dataset` where the duplicates are removed according to
#'   the given column.
#'
#' @family Utils Python Data Management Developers
#' @export
reduce_to_unique <- function(dataset_to_reduce, column_name) {
  selected_column <- dataset_to_reduce$data$column(column_name)
  unique_values <- pyarrow$compute$unique(selected_column)
  # Without duplicates the data set is returned unchanged. A selection would create an
  # indices mapping that is passed on to every concatenated data set.
  if (reticulate::py_len(unique_values) == dataset_to_reduce$num_rows) {
    return(dataset_to_reduce)
  }
  unique_indices <- pyarrow$compute$index_in(unique_values, selected_column)
  reduced_dataset <- dataset_to_reduce$select(unique_indices)
  return(reduced_dataset)
}

#' @title Convert class vector to arrow data set
#' @description Function converts a vector of class indices into an arrow data set.
#'
#' @param vector `vector` of class indices.
#' @return Returns a data set of class `datasets.arrow_dataset.Dataset` containing the class indices.
#'
#' @family Utils Python Data Management Developers
#' @export
class_vector_to_py_dataset <- function(vector) {
  data_frame <- as.data.frame(vector)
  data_frame$id <- names(vector)
  colnames(data_frame) <- c("labels", "id")
  if (nrow(data_frame) == 1L) {
    # A single row is duplicated because vectors of length one are converted to scalars.
    # flatten_indices removes the indices mapping of the selection.
    data_frame <- rbind(data_frame, data_frame)
    data_list <- as.list(data_frame)
    data_dict <- reticulate::dict(data_list)
    dataset <- datasets$Dataset$from_dict(data_dict)
    dataset <- dataset$select(indices = list(0L))$flatten_indices()
  } else {
    data_list <- as.list(data_frame)
    data_dict <- reticulate::dict(data_list)
    dataset <- datasets$Dataset$from_dict(data_dict)
  }
  return(dataset)
}


#' @title Tensor_to_numpy
#' @description Function converts a tensor into a numpy array in order to allow further operations in *R*.
#'
#' @param object Object of any class.
#' @return In the case the object is of class `torch.Tensor` it returns a numpy error.
#' If the tensor requires a gradient and/or is on gpu it is detached and converted.
#' If the object is not of class `torch.Tensor` the original object is returned.
#'
#' @family Utils Python Data Management Developers
#' @export
tensor_to_numpy <- function(object) {
  if (inherits(object, "torch.Tensor")) {
    if (object$requires_grad) {
      if (object$is_cuda) {
        return(object$detach()$cpu()$numpy())
      } else {
        return(object$detach()$numpy())
      }
    } else if (object$is_cuda) {
      return(object$detach()$cpu()$numpy())
    } else {
      return(object$numpy())
    }
  } else {
    return(object)
  }
}

#' @title Convert list of tensors into numpy arrays
#' @description Function converts tensors within a `list` into numpy arrays in order to allow further operations in *R*.
#'
#' @param tensor_list `list` of objects.
#' @return Returns the same `list` with the exception that objects of class `torch.Tensor` are transformed into numpy arrays.
#' If the tensor requires a gradient and/or is on gpu it is detached and converted.
#' If the object in a list is not of this class the original object is returned.
#'
#' @family Utils Python Data Management Developers
#' @export
tensor_list_to_numpy <- function(tensor_list) {
  for (i in seq_along(tensor_list)) {
    tensor_list[i] <- list(
      tensor_to_numpy(tensor_list[[i]])
    )
  }
  return(tensor_list)
}

#' @title Extract column
#' @description Function extracts the content of a column from a python data set in order to allow further operations in *R*.
#'
#' @param py_dataset `datasets.arrow_dataset.Dataset` data set to extract the column from.
#' @param column_name `string` Name of the column to extract.
#' @param format `string` Format of the requested data.
#' * `"R"` returns the data as a R object.
#' * `"torch"` returns the data as PyTorch tensors.
#' * `"numpy"` returns the data as numpy array.
#' @return Returns a `vector`, `matrix` or `array` for `format="R"`. In all other
#' cases the requested format is returned.
#'
#' @importFrom utils head
#'
#' @family Utils Python Data Management Developers
#' @export
extract_column_from_py_dataset <- function(py_dataset, column_name, format = "R") {
  check_class_and_type(
    object = column_name,
    object_name = "column_name",
    allow_NULL = FALSE,
    type_classes = "string"
  )
  check_class_and_type(
    object = py_dataset,
    object_name = "py_dataset",
    allow_NULL = FALSE,
    type_classes = "datasets.arrow_dataset.Dataset"
  )

  if (datasets_version_above_3_6()) {
    data_column <- py_dataset$select_columns(column_name)
    if (format == "R") {
      if (data_column$num_rows == 1L) {
        data_column <- data_column$`repeat`(2L)

        r_column <- read_all_rows_of_column(data_column, column_name, "numpy")

        if (is.array(r_column) || is.matrix(r_column)) {
          r_column <- utils::head(r_column, n = 1L)
        }
      } else {
        r_column <- read_all_rows_of_column(data_column, column_name, "numpy")
      }

      if (length(dim(r_column)) <= 1L) {
        r_column <- as.vector(r_column)
      }
      if (is.list(r_column)) {
        r_column <- unlist(r_column)
      }
      return(r_column)
    } else {
      if (data_column$num_rows == 1L) {
        # A single case is returned without the dimension for the cases
        formatted <- data_column$with_format(type = format, columns = list(column_name))
        r_column <- reticulate::py_get_item(formatted, 0L)[[column_name]]
      } else {
        r_column <- read_all_rows_of_column(data_column, column_name, format)
      }
      if (format == "numpy") {
        r_column <- reticulate::r_to_py(r_column)
      }
      return(r_column)
    }
  } else {
    if (format == "R") {
      # The format is set only for a view. py_dataset is not changed.
      r_column <- py_dataset$with_format("numpy")[[column_name]]
      if (length(dim(r_column)) <= 1L) {
        r_column <- as.vector(r_column)
      }
      return(r_column)
    } else {
      r_column <- py_dataset$with_format(format)[[column_name]]
      if (format == "numpy") {
        r_column <- reticulate::r_to_py(r_column)
      }
      return(r_column)
    }
  }
}

# Reads all rows of a column in one block. A slice is passed instead of a vector with the index of every row.
# The format is set only for the returned view and does not change py_dataset.
read_all_rows_of_column <- function(py_dataset, column_name, format) {
  formatted <- py_dataset$with_format(type = format, columns = list(column_name))
  batch <- reticulate::py_get_item(formatted, reticulate::py_eval("slice(None)", convert = FALSE))
  return(batch[[column_name]])
}

# The version of 'datasets' does not change within a session. Requesting the version
# imports the package and is therefore cached after the first successful request.
.py_data_management_cache <- new.env(parent = emptyenv())
datasets_version_above_3_6 <- function() {
  if (is.null(.py_data_management_cache$datasets_above_3_6)) {
    version <- get_py_package_version("datasets")
    if (is.na(version)) {
      return(check_versions(a = version, operator = ">", b = "3.6.0"))
    }
    .py_data_management_cache$datasets_above_3_6 <- check_versions(a = version, operator = ">", b = "3.6.0")
  }
  return(.py_data_management_cache$datasets_above_3_6)
}

#' @title File path for caching data sets
#' @description Function creates a valid file path for the argument `cache_file_name` of classes
#' `"datasets.arrow_dataset.Dataset"` from the python library 'datasets'. The aim of the
#' function is to ensure compatibility between different versions of 'datasets'.
#'
#' @param file_path `string` file path without file extension.
#' @return Returns a file path as `string`.
#'
#' @family Utils Python Data Management Developers
create_py_dataset_cache_file_path <- function(file_path) {
  if (check_versions(
    a = get_py_package_version("datasets"),
    operator = ">",
    b = "3.6.0"
  )) {
    return(paste0(file_path, ".cache"))
  } else {
    return(file_path)
  }
}
