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

#' @title Abstract class for large data sets containing text embeddings
#' @description This object stores text embeddings which are usually produced by an object of class
#'   [TextEmbeddingModel]. The data of this objects is not stored in memory directly. By using memory mapping these
#'   objects allow to work with data sets which do not fit into memory/RAM.
#'
#'   [LargeDataSetForTextEmbeddings] are used for storing and managing the text embeddings created with objects of class
#'   [TextEmbeddingModel]. Objects of class [LargeDataSetForTextEmbeddings] serve as input for objects of class
#'   [ClassifiersBasedOnTextEmbeddings] and [TEFeatureExtractor]. The main aim of this class is to provide a
#'   structured link between embedding models and classifiers. Since objects of this class save information on the text
#'   embedding model that created the text embedding it ensures that only embeddings generated with same embedding model
#'   are combined. Furthermore, the stored information allows objects to check if embeddings of the correct text
#'   embedding model are used for training and predicting.
#'
#'   This class is not designed for a direct use.
#'
#' @return Returns a new object of this class.
#' @export
#' @family Data Management
LargeDataSetForTextEmbeddings <- R6::R6Class(
  classname = "LargeDataSetForTextEmbeddings",
  inherit = LargeDataSetBase,
  private = list(
    # model_name `string` Name of the model that generates this embedding.
    model_name = NA,


    # Label of the model that generates this embedding.
    model_label = NA,


    # Date when the embedding generating model was created.
    model_date = NA,


    # Method of the underlying embedding model
    model_method = NA,


    # Version of the model that generated this embedding.
    model_version = NA,


    # Language of the model that generated this embedding.
    model_language = NA,


    # Maximal number of tokens that processes the generating model for a chunk.
    param_seq_length = NA,


    # Number of tokens that were added at the beginning of the sequence for the next chunk by this model.
    param_overlap = NA,

    # Maximal number of chunks which are supported by the generating model.
    param_chunks = NA,

    # Features of the embeddings
    param_features = NA,

    # Minimal layer to be included in the creation of embeddings.
    param_emb_layer_min = NA,

    # Maximal layer to be included in the creation of embeddings.
    param_emb_layer_max = NA,

    # Type of pooling tokens embeddings within each layer.
    param_emb_pool_type = NA,

    # Value used for indicating padding.
    param_pad_value = NA,

    # Aggregation method of the hidden states. Deprecated. Included for backward compatibility.
    param_aggregation = NA,

    # List containing information on the feature extractor if the embeddings are compressed.
    feature_extractor = list(),

    # Variable for checking if the object is successfully configured. Only is this is TRUE the object can be used
    configured = FALSE,

    # Method for setting configured to TRUE
    set_configuration_to_TRUE = function() {
      private$configured <- TRUE
    },

    # Method for checking if the configuration is done successfully
    check_config_for_TRUE = function() {
      if (!private$configured) {
        stop("The object is not configured. Please call the method configure.")
      }
    },

    # Method for checking if text embeddings of another object can be added to this data set.
    # embeddings is an object of class EmbeddedText or LargeDataSetForTextEmbeddings. Embeddings can
    # only be combined if they were created by the same TextEmbeddingModel, compressed by the same
    # TEFeatureExtractor (or both not compressed), and use the same shape and pad value. Otherwise the
    # embeddings are not comparable and the checks of the models using this data set would rely on
    # wrong information.
    check_compatibility = function(embeddings) {
      # Values that are NULL or NA on both sides are treated as equal
      is_same <- function(a, b) {
        if (is.null_or_na(a) || is.null_or_na(b)) {
          return(is.null_or_na(a) && is.null_or_na(b))
        }
        return(identical(as.character(a), as.character(b)))
      }
      describe <- function(x) {
        if (is.null_or_na(x)) "not set" else as.character(x)
      }

      mismatches <- NULL

      other_model_name <- embeddings$get_model_info()$model_name
      if (!is_same(private$model_name, other_model_name)) {
        mismatches <- append(mismatches, paste0(
          "TextEmbeddingModel: ", describe(private$model_name), " vs. ", describe(other_model_name)
        ))
      }

      this_fe <- self$get_feature_extractor_info()$model_name
      other_fe <- embeddings$get_feature_extractor_info()$model_name
      if (!is_same(this_fe, other_fe)) {
        mismatches <- append(mismatches, paste0(
          "TEFeatureExtractor: ", if (is.null_or_na(this_fe)) "not compressed" else this_fe,
          " vs. ", if (is.null_or_na(other_fe)) "not compressed" else other_fe
        ))
      }

      if (!is_same(self$get_times(), embeddings$get_times())) {
        mismatches <- append(mismatches, paste0(
          "times: ", describe(self$get_times()), " vs. ", describe(embeddings$get_times())
        ))
      }
      if (!is_same(self$get_features(), embeddings$get_features())) {
        mismatches <- append(mismatches, paste0(
          "features: ", describe(self$get_features()), " vs. ", describe(embeddings$get_features())
        ))
      }
      if (!is_same(self$get_pad_value(), embeddings$get_pad_value())) {
        mismatches <- append(mismatches, paste0(
          "pad value: ", describe(self$get_pad_value()), " vs. ", describe(embeddings$get_pad_value())
        ))
      }

      if (length(mismatches) > 0L) {
        stop(
          "The text embeddings cannot be added because they are not compatible with this data set ",
          "(this data set vs. new embeddings):\n",
          paste0("* ", mismatches, collapse = "\n"),
          call. = FALSE
        )
      }
    },

    # Adds a data set. An id may occur several times only with identical embeddings. Otherwise it is
    # not clear which embeddings belong to the id. In this case an error is raised and nothing is added.
    add = function(new_dataset) {
      if (!is.null(new_dataset) && new_dataset$num_rows > 0L) {
        new_ids <- extract_column_from_py_dataset(new_dataset, "id")
        if (is.null(private$data)) {
          conflicting_ids <- get_ids_with_different_embeddings(
            py_datasets = list(new_dataset),
            ids_list = list(new_ids)
          )
        } else {
          conflicting_ids <- get_ids_with_different_embeddings(
            py_datasets = list(private$data, new_dataset),
            ids_list = list(self$get_ids(), new_ids)
          )
        }
        if (length(conflicting_ids) > 0L) {
          stop_ids_with_different_embeddings(conflicting_ids)
        }
      }
      super$add(new_dataset)
    },

    #-------------------------------------------------------------------------
    # This Method updates the model config in the case that new parameters have been
    # introduced
    update_model_config = function() {
      current_pkg_version <- self$get_package_versions()$r_package_versions$aifeducation
      if (is.null_or_na(current_pkg_version)) {
        need_update <- TRUE
      } else {
        if (check_versions(
          a = packageVersion("aifeducation"),
          operator = ">",
          b = self$get_package_versions()$r_package_versions$aifeducation
        )) {
          need_update <- TRUE
        } else {
          need_update <- FALSE
        }
      }

      if (need_update) {
        param_dict <- get_param_dict()
        if (is.function(self$configure)) {
          param_names_new <- rlang::fn_fmls_names(self$configure)
          for (param in param_names_new) {
            if (is_valid_and_exportable_param(arg_name = param, param_dict = param_dict)) {
              if (is.null(private[[param]])) {
                if (!is.null(param_dict[[param]]$default_historic)) {
                  private[[param]] <- list(param_dict[[param]]$default_historic)
                } else {
                  stop("Historic default for ", param, " is missing in parameter dictionary.")
                }
              }
            }
          }
          # Update Package version for the model
          private$r_package_versions$aifeducation <- packageVersion("aifeducation")
        } else {
          warning("Class does not have a method `configure`.")
        }
      }
    }
  ),
  public = list(
    #' @description Creates a new object representing text embeddings.
    #'
    #' @param model_name `string` Name of the model that generates this embedding.
    #' @param model_label `string` Label of the model that generates this embedding.
    #' @param model_date `string` Date when the embedding generating model was created.
    #' @param model_method `string` Method of the underlying embedding model.
    #' @param model_version `string` Version of the model that generated this embedding.
    #' @param model_language `string` Language of the model that generated this embedding.
    #' @param param_seq_length `int` Maximum number of tokens that processes the generating model for a chunk.
    #' @param param_chunks `int` Maximum number of chunks which are supported by the generating model.
    #' @param param_features `int` Number of dimensions of the text embeddings.
    #' @param param_overlap `int` Number of tokens that were added at the beginning of the sequence for the next chunk
    #'   by this model.
    #' @param param_emb_layer_min `int` or `string` determining the first layer to be included in the creation of
    #'   embeddings.
    #' @param param_emb_layer_max `int` or `string` determining the last layer to be included in the creation of
    #'   embeddings.
    #' @param param_emb_pool_type `string` determining the method for pooling the token embeddings within each layer.
    #' @param param_pad_value `r get_param_doc_desc("param_pad_value")`
    #' @param param_aggregation `string` Aggregation method of the hidden states. Deprecated. Only included for backward
    #'   compatibility.
    #' @return The method returns a new object of this class.
    configure = function(model_name = NA,
                         model_label = NA,
                         model_date = NA,
                         model_method = NA,
                         model_version = NA,
                         model_language = NA,
                         param_seq_length = NA,
                         param_chunks = NULL,
                         param_features = NULL,
                         param_overlap = NULL,
                         param_emb_layer_min = NULL,
                         param_emb_layer_max = NULL,
                         param_emb_pool_type = NULL,
                         param_pad_value = -100L,
                         param_aggregation = NULL) {
      private$model_name <- model_name
      private$model_label <- model_label
      private$model_date <- model_date
      private$model_method <- model_method
      private$model_version <- model_version
      private$model_language <- model_language
      private$param_seq_length <- param_seq_length
      private$param_overlap <- param_overlap

      private$param_features <- param_features
      private$param_chunks <- param_chunks
      private$param_pad_value <- param_pad_value

      private$param_emb_layer_min <- param_emb_layer_min
      private$param_emb_layer_max <- param_emb_layer_max
      private$param_emb_pool_type <- param_emb_pool_type

      private$param_aggregation <- param_aggregation

      # Finalize configuration
      private$set_configuration_to_TRUE()
    },
    #-------------------------------------------------------------------------
    #' @description Method for checking if the model was successfully configured. An object can only be used if this
    #'   value is `TRUE`.
    #' @return `bool` `TRUE` if the model is fully configured. `FALSE` if not.
    is_configured = function() {
      return(private$configured)
    },
    #--------------------------------------------------------------------------
    #' @description Method for requesting the name (unique id) of the underlying text embedding model.
    #' @return Returns a `string` describing name of the text embedding model.
    get_text_embedding_model_name = function() {
      return(private$model_name)
    },
    #--------------------------------------------------------------------------
    #' @description Method for retrieving information about the model that generated this embedding.
    #' @return `list` containing all saved information about the underlying text embedding model.
    get_model_info = function() {
      tmp <- list(
        model_name = private$model_name,
        model_label = private$model_label,
        model_date = private$model_date,
        model_method = private$model_method,
        model_version = private$model_version,
        model_language = private$model_language,
        param_seq_length = private$param_seq_length,
        param_chunks = private$param_chunks,
        param_features = private$param_features,
        param_overlap = private$param_overlap,
        param_emb_layer_min = private$param_emb_layer_min,
        param_emb_layer_max = private$param_emb_layer_max,
        param_emb_pool_type = private$param_emb_pool_type,
        param_aggregation = private$param_aggregation,
        param_pad_value = private$param_pad_value
      )
      return(tmp)
    },
    #--------------------------------------------------------------------------
    #' @description loads an object of class [LargeDataSetForTextEmbeddings] from disk and updates the object to the
    #'   current version of the package.
    #' @param dir_path Path where the data set set is stored.
    #' @return Method does not return anything. It loads an object from disk.
    load_from_disk = function(dir_path) {
      if (self$is_configured()) {
        stop("The object has already been configured. If you would like to add
             data please create a new object or use one of the following methods:
             'load', 'add_embeddings_from_array', 'add_embeddings_from_EmbeddedText' or
             'add_embeddings_from_LargeDataSetForTextEmbeddings'.")
      }

      # Load R file
      config_file <- load_R_config_state(dir_path)

      # Set configuration
      self$configure(
        model_name = config_file$private$model_name,
        model_label = config_file$private$model_label,
        model_date = config_file$private$model_date,
        model_method = config_file$private$model_method,
        model_version = config_file$private$model_version,
        model_language = config_file$private$model_language,
        param_seq_length = config_file$private$param_seq_length,
        param_chunks = config_file$private$param_chunks,
        param_features = config_file$private$param_features,
        param_overlap = config_file$private$param_overlap,
        param_emb_layer_min = config_file$private$param_emb_layer_min,
        param_emb_layer_max = config_file$private$param_emb_layer_max,
        param_emb_pool_type = config_file$private$param_emb_pool_type,
        param_aggregation = config_file$private$param_aggregation,
        param_pad_value = config_file$private$param_pad_value
      )

      # Update model configuration if necessary
      private$update_model_config()

      # Check for feature extractor and add information
      if (!is.null_or_na(config_file$private$feature_extractor$model_name)) {
        self$add_feature_extractor_info(
          model_name = config_file$private$feature_extractor$model_name,
          model_label = config_file$private$feature_extractor$model_label,
          features = config_file$private$feature_extractor$features,
          times= config_file$private$feature_extractor$times,
          method = config_file$private$feature_extractor$method,
          noise_factor = config_file$private$feature_extractor$noise_factor,
          optimizer = config_file$private$feature_extractor$optimizer
        )
      }

      # Load data set
      self$load(dir_path)
    },
    #--------------------------------------------------------------------------
    #' @description Method for retrieving the label of the model that generated this embedding.
    #' @return `string` Label of the corresponding text embedding model
    get_model_label = function() {
      private$check_config_for_TRUE()
      return(private$transformer_components$ml_framework)
    },

    #--------------------------------------------------------------------------
    #' @description Method setting information on the [TEFeatureExtractor] that was used to reduce the number of
    #'   dimensions of the text embeddings. This information should only be used if a [TEFeatureExtractor] was applied.
    #' @param model_name `string` Name of the underlying [TextEmbeddingModel].
    #' @param model_label `string` Label of the underlying [TextEmbeddingModel].
    #' @param features `int` Number of dimension (features) for the **compressed** text embeddings.
    #' @param times `int` Number of time steps/chunks for the **compressed** text embeddings.
    #' @param method `string` Method that the [TEFeatureExtractor] applies for genereating the compressed text
    #'   embeddings.
    #' @param noise_factor `double` Noise factor of the [TEFeatureExtractor].
    #' @param optimizer `string` Optimizer used during training the [TEFeatureExtractor].
    #' @return Method does nothing return. It sets information on a [TEFeatureExtractor].
    add_feature_extractor_info = function(model_name,
                                          model_label = NA,
                                          features = NA,
                                          times=NA,
                                          method = NA,
                                          noise_factor = NA,
                                          optimizer = NA) {
      private$feature_extractor <- list(
        model_name = model_name,
        model_label = model_label,
        features = features,
        times=times,
        method = method,
        noise_factor = noise_factor,
        optimizer = optimizer
      )
    },

    #--------------------------------------------------------------------------
    #' @description Method for receiving information on the [TEFeatureExtractor] that was used to reduce the number of
    #'   dimensions of the text embeddings.
    #' @return Returns a `list` with information on the [TEFeatureExtractor]. If no [TEFeatureExtractor] was used it
    #'   returns `NULL`.
    get_feature_extractor_info = function() {
      if (is.null_or_na(private$feature_extractor$model_name)) {
        return(NULL)
      } else {
        return(private$feature_extractor)
      }
    },

    #--------------------------------------------------------------------------
    #' @description Checks if the text embedding were reduced by a [TEFeatureExtractor].
    #' @return Returns `TRUE` if the number of dimensions was reduced by a [TEFeatureExtractor]. If not return `FALSE`.
    is_compressed = function() {
      return(!is.null_or_na(private$feature_extractor$model_name))
    },

    #--------------------------------------------------------------------------
    #' @description Number of chunks/times of the text embeddings.
    #' @return Returns an `int` describing the number of chunks/times of the text embeddings.
    get_times = function() {
      if (self$is_compressed()) {
        return(private$feature_extractor$times)
      } else {
        return(private$param_chunks)
      }
    },

    #--------------------------------------------------------------------------
    #' @description Number of actual features/dimensions of the text embeddings.In the case a [TEFeatureExtractor] was
    #'   used the number of features is smaller as the original number of features. To receive the original number of
    #'   features (the number of features before applying a [TEFeatureExtractor]) you can use the method
    #'   `get_original_features` of this class.
    #' @return Returns an `int` describing the number of features/dimensions of the text embeddings.
    get_features = function() {
      if (self$is_compressed()) {
        return(private$feature_extractor$features)
      } else {
        return(private$param_features)
      }
    },

    #--------------------------------------------------------------------------
    #' @description Number of original features/dimensions of the text embeddings.
    #' @return Returns an `int` describing the number of features/dimensions if no [TEFeatureExtractor]) is used or
    #'   before a [TEFeatureExtractor]) is applied.
    get_original_features = function() {
      return(private$param_features)
    },

    #-------------------------------------------------------------------------
    #' @description Value for indicating padding.
    #' @return Returns an `int` describing the value used for padding.
    get_pad_value = function() {
      return(private$param_pad_value)
    },

    #--------------------------------------------------------------------------
    #' @description Method for adding new data to the data set from an `array`. An `array` carries no information on
    #'   the [TextEmbeddingModel] and the [TEFeatureExtractor] that created the embeddings. Please make sure that the
    #'   embeddings were created in the same way as the embeddings of this data set and use the same pad value. An id
    #'   may occur several times only with identical text embeddings. Otherwise an error is raised and nothing is
    #'   added. To reduce the data set to unique cases call the method `reduce_to_unique_ids`.
    #' @param embedding_array `array` containing the text embeddings.
    #' @return The method does not return anything. It adds new data to the data set.
    add_embeddings_from_array = function(embedding_array) {
      private$check_config_for_TRUE()

      if (!is.array(embedding_array)) {
        stop("Input must be an array.")
      }
      if (self$get_features() != dim(embedding_array)[3L]) {
        stop("The number of features does not fit to the underlying
             text embedding model. Please check if you either used compressed
             embedding for a dataset of uncompressed embeddings or uncrompressed
             embeddings for a dataset of compressed embeddings.")
      }
      if (self$get_times() != dim(embedding_array)[2L]) {
        stop("Number of times respective chunks does not fit to the underlying text embedding model.")
      }

      # Create new dataset. A single case needs no special handling. The embeddings are stored as Array2D with float32.
      new_dataset <- create_embeddings_py_dataset(
        embeddings = embedding_array,
        length = get_n_chunks(
          text_embeddings = embedding_array,
          features = self$get_features(),
          times = self$get_times(),
          pad_value = self$get_pad_value()
        )
      )
      # add dataset
      private$add(new_dataset)
    },

    #--------------------------------------------------------------------------
    #' @description Method for adding new data to the data set from an [EmbeddedText]. The embeddings must be created
    #'   by the same [TextEmbeddingModel], compressed by the same [TEFeatureExtractor] (or not compressed), and use the
    #'   same number of times, features, and pad value as this data set. Otherwise an error is raised. An id may occur
    #'   several times only with identical text embeddings. Otherwise an error is raised and nothing is added. To
    #'   reduce the data set to unique cases call the method `reduce_to_unique_ids`.
    #' @param EmbeddedText Object of class [EmbeddedText].
    #' @return The method does not return anything. It adds new data to the data set.
    add_embeddings_from_EmbeddedText = function(EmbeddedText) {
      private$check_config_for_TRUE()

      if (!inherits(EmbeddedText, "EmbeddedText")) {
        stop("Input must be an object of class EmbeddedText.")
      }

      # The embeddings must be comparable with the embeddings of this data set
      private$check_compatibility(EmbeddedText)

      # Select array
      embedding_array <- EmbeddedText$embeddings

      if (self$get_features() != dim(embedding_array)[3L]) {
        stop("The number of features does not fit to the underlying
             text embedding model. Please check if you either used compressed
             embedding for a dataset of uncompressed embeddings or uncrompressed
             embeddings for a dataset of compressed embeddings.")
      }
      if (self$get_times() != dim(embedding_array)[2L]) {
        stop("Number of times respective chunks does not fit to the underlying text embedding model.")
      }

      # Create new dataset. A single case needs no special handling. The embeddings are stored as Array2D with float32.
      new_dataset <- create_embeddings_py_dataset(
        embeddings = embedding_array,
        length = get_n_chunks(
          text_embeddings = embedding_array,
          features = self$get_features(),
          times = self$get_times(),
          pad_value = self$get_pad_value()
        )
      )
      # add dataset
      private$add(new_dataset)
    },
    #--------------------------------------------------------------------------
    #' @description Method for adding new data to the data set from an [LargeDataSetForTextEmbeddings]. The embeddings
    #'   must be created by the same [TextEmbeddingModel], compressed by the same [TEFeatureExtractor] (or not
    #'   compressed), and use the same number of times, features, and pad value as this data set. Otherwise an error is
    #'   raised. An id may occur several times only with identical text embeddings. Otherwise an error is raised and
    #'   nothing is added. To reduce the data set to unique cases call the method `reduce_to_unique_ids`.
    #' @param dataset Object of class [LargeDataSetForTextEmbeddings].
    #' @return The method does not return anything. It adds new data to the data set.
    add_embeddings_from_LargeDataSetForTextEmbeddings = function(dataset) {
      private$check_config_for_TRUE()

      # Argument Checking
      check_class(object = dataset, classes = "LargeDataSetForTextEmbeddings", allow_NULL = FALSE)

      # The embeddings must be comparable with the embeddings of this data set
      private$check_compatibility(dataset)

      # Add new data
      private$add(dataset$get_dataset())
    },
    #--------------------------------------------------------------------------
    #' @description Method for adding new data to the data set from an arrow data set. The data set must contain the
    #'   columns `"id"`, `"input"` and `"length"`. The column `"input"` must store the embeddings as `Array2D` with
    #'   `float32` and the shape (times, features) of this data set. An arrow data set carries no information on the
    #'   [TextEmbeddingModel] and the [TEFeatureExtractor] that created the embeddings. Please make sure that the
    #'   embeddings were created in the same way as the embeddings of this data set and use the same pad value. An id
    #'   may occur several times only with identical text embeddings. Otherwise an error is raised and nothing is
    #'   added. To reduce the data set to unique cases call the method `reduce_to_unique_ids`.
    #' @param dataset Object of class `datasets.arrow_dataset.Dataset`.
    #' @return The method does not return anything. It adds new data to the data set.
    add_embeddings_from_py_dataset = function(dataset) {
      private$check_config_for_TRUE()
      check_class(object = dataset, classes = "datasets.arrow_dataset.Dataset", allow_NULL = FALSE)

      expected_features <- aife$CLSDatasets$embeddings_features(
        times = as.integer(self$get_times()),
        features = as.integer(self$get_features())
      )
      if (!isTRUE(dataset$features == expected_features)) {
        stop(
          "The columns of the data set do not fit to this data set. Necessary: ",
          reticulate::py_str(expected_features), ". Provided: ", reticulate::py_str(dataset$features), "."
        )
      }
      private$add(dataset)
    },
    #--------------------------------------------------------------------------
    #' @description Reduces the data set to a data set containing only unique ids. In the case an id exists multiple
    #'  times in the data set the first case remains in the data set. The other cases are dropped. An id may only occur
    #'  several times with identical text embeddings. Otherwise an error is raised and the data set is not changed.
    #'
    #'  **Attention** Calling this method will change the data set in place.
    #' @return Method does not return anything. It changes the data set of this object in place.
    reduce_to_unique_ids = function() {
      if (!is.null(private$data)) {
        conflicting_ids <- get_ids_with_different_embeddings(
          py_datasets = list(private$data),
          ids_list = list(self$get_ids())
        )
        if (length(conflicting_ids) > 0L) {
          stop_ids_with_different_embeddings(conflicting_ids)
        }
      }
      super$reduce_to_unique_ids()
    },
    #--------------------------------------------------------------------------
    #' @description Loads a data set from disk. Data sets of older versions storing the embeddings as nested lists
    #'   with `float64` are converted to `Array2D` with `float32`.
    #' @param dir_path Path where the data set is stored.
    #' @return Method does not return anything. It loads a data set from disk.
    load = function(dir_path) {
      super$load(dir_path)
      private$data <- aife$CLSDatasets$ensure_embeddings_format(
        dataset = private$data,
        cache_file_name = file.path(create_and_get_tmp_dir(), paste0(generate_id(15L), ".arrow"))
      )
    },
    #--------------------------------------------------------------------------
    #' @description Method for converting this object to an object of class [EmbeddedText].
    #'
    #'   **Attention** This object uses memory mapping to allow the usage of data sets
    #'   that do not fit into memory. By calling this method the data set will be loaded and stored into memory/RAM.
    #'   This may lead to an out-of-memory error.
    #' @return LargeDataSetForTextEmbeddings an object of class [EmbeddedText] which is stored in the memory/RAM.
    convert_to_EmbeddedText = function() {
      private$check_config_for_TRUE()

      new_data_set <- EmbeddedText$new()
      new_data_set$configure(
        model_name = private$model_name,
        model_label = private$model_label,
        model_date = private$model_date,
        model_method = private$model_method,
        model_version = private$model_version,
        model_language = private$model_language,
        param_seq_length = private$param_seq_length,
        param_chunks = private$param_chunks,
        param_features = private$param_features,
        param_overlap = private$param_overlap,
        param_emb_layer_min = private$param_emb_layer_min,
        param_emb_layer_max = private$param_emb_layer_max,
        param_emb_pool_type = private$param_emb_pool_type,
        param_aggregation = private$param_aggregation,
        embeddings = py_dataset_to_embeddings(self$get_dataset()),
        param_pad_value = private$param_pad_value
      )

      if (self$is_compressed()) {
        new_data_set$add_feature_extractor_info(
          model_name = private$feature_extractor$model_name,
          model_label = private$feature_extractor$model_label,
          features = private$feature_extractor$features,
          times = private$feature_extractor$times,
          method = private$feature_extractor$method,
          noise_factor = private$feature_extractor$noise_factor,
          optimizer = private$feature_extractor$optimizer
        )
      }
      return(new_data_set)
    },
    #' @description Print method for classifiers.
    #' @return Prints a short description of the object.
    print = function() {
      current_colnames <- self$get_colnames()
      rows <- c("Object", "Columns", "Rows", "Times", "Features", "Pad Value")
      padded_rows <- pad_str(rows, width = NULL, pad = " ", end = ": ")
      message(
        appendLF = FALSE,
        padded_rows[1L], class(self)[1L], "\n",
        padded_rows[2L], toString(current_colnames), "\n",
        padded_rows[3L], self$n_rows(), "\n",
        padded_rows[4L], self$get_times(), "\n",
        padded_rows[5L], self$get_features(), "\n",
        padded_rows[6L], self$get_pad_value(), "\n"
      )
    }
  )
)

# Add the model to the user list
DataSetsIndex$LargeDataSetForTextEmbeddings <- ("LargeDataSetForTextEmbeddings")
