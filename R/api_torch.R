#' @title Build optimizer hyperparameters list
#' @name .torch_optim_params
#' @keywords internal
#' @noRd
#' @description Extracts the optimizer formals (minus the `params` argument)
#' and overrides them with any user-supplied optimizer hyperparameters.
#' @param optimizer   Torch optimizer function.
#' @param opt_hparams User-supplied optimizer hyperparameters.
#' @return Named list of optimizer hyperparameters.
.torch_optim_params <- function(optimizer, opt_hparams) {
    optim_params_function <- formals(optimizer)[-1L]
    .check_opt_hparams(opt_hparams, optim_params_function)
    optim_params_function <- utils::modifyList(
        x = optim_params_function,
        val = opt_hparams
    )
    optim_params_function
}
#' @title Set the torch random seed
#' @name .torch_set_seed
#' @keywords internal
#' @noRd
#' @description Draws the torch seed from the R generator, which is the
#' stream of the training (`.rng_enter()`), and sets it as the manual seed.
#' @return The torch seed, kept in the model environment.
.torch_set_seed <- function() {
    torch_seed <- sample.int(100000L, 1L)
    torch::torch_manual_seed(torch_seed)
    torch_seed
}
#' @title Serialize torch model
#' @name .torch_serialize_model
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Serializes a torch model to be used in parallel processing
#' @param model        Torch model
#' @return serialized model
.torch_serialize_model <- function(model) {
    # Open raw connection
    con <- rawConnection(raw(), open = "wb")
    # Close connection on exit
    on.exit(close(con), add = TRUE)
    # Serialize and save torch model on connection
    torch::torch_save(model$state_dict(), con)
    # Read serialized model and return
    rawConnectionValue(con)
}
#' @title Unserialize torch model
#' @name .torch_unserialize_model
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Unserializes a torch model
#' @param raw     Serialized Torch model
#' @return Torch model
.torch_unserialize_model <- function(model, raw) {
    # If model is already loaded return model
    if (.has(.try(model$device, .default = NULL))) {
        return(model)
    }
    # Open raw connection to read model
    con <- rawConnection(raw)
    # Close connection on exit
    on.exit(close(con), add = TRUE)
    # Unserialize and load torch model from connection and return
    state <- torch::torch_load(con)
    model$load_state_dict(state)
    model
}
#' @title Torch module for Conv1D + Batch Norm + Relu + Dropout
#' @name .torch_conv1D_batch_norm_relu_dropout
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch conv1d module composed of:
#' (a) 1d convolution; (b) batch normalization;
#' (c) relu activation; (d) dropout;
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#' @param kernel_size       Size of 1D convolutional kernel.
#' @param padding           Padding added to both sides of the input.
#' @param dropout_rate      Dropout rate for linear module.
#'
#' @return A conv1D tensor block.
#'
# module for 1D convolution with batch normalization and dropout
.torch_conv1D_batch_norm_relu_dropout <- torch::nn_module(
    classname = "conv1D_batch_norm_relu_dropout",
    initialize = function(input_dim,
                          output_dim,
                          kernel_size,
                          padding,
                          dropout_rate) {
        self$block <- torch::nn_sequential(
            torch::nn_conv1d(
                in_channels = input_dim,
                out_channels = output_dim,
                kernel_size = kernel_size,
                padding = padding
            ),
            torch::nn_batch_norm1d(num_features = output_dim),
            torch::nn_relu(),
            torch::nn_dropout(p = dropout_rate)
        )
    },
    forward = function(x) {
        self$block(x)
    }
)

#' @title Torch module for Conv1D + Batch Norm + Relu
#' @name .torch_conv1D_batch_norm_relu
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch conv1d module composed of:
#' (a) 1d convolution; (b) batch normalization;
#' (c) relu activation
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#' @param kernel_size       Size of 1D convolutional kernel.
#' @param padding           Padding added to both sides of the input.
#'
#' @return A conv1D tensor block.
#'
# module for 1D convolution with batch normalization and dropout
.torch_conv1D_batch_norm_relu <- torch::nn_module(
    classname = "conv1D_batch_norm_relu",
    initialize = function(input_dim,
                          output_dim,
                          kernel_size,
                          padding = 0L) {
        self$block <- torch::nn_sequential(
            torch::nn_conv1d(
                in_channels = input_dim,
                out_channels = output_dim,
                kernel_size = kernel_size,
                padding = padding
            ),
            torch::nn_batch_norm1d(num_features = output_dim),
            torch::nn_relu()
        )
    },
    forward = function(x) {
        self$block(x)
    }
)

#' @title Torch module for BatchNorm + Conv1D + Batch Norm + Relu
#' @name .torch_batch_conv1D_batch_norm_relu
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch conv1d module composed of:
#' (a) 1d convolution; (b) batch normalization;
#' (c) relu activation
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#' @param kernel_size       Size of 1D convolutional kernel.
#' @param padding           Padding added to both sides of the input.
#'
#' @return A conv1D tensor block.
#'
# module for 1D convolution with batch normalization and dropout
.torch_batch_conv1D_batch_norm_relu <- torch::nn_module(
    classname = "conv1D_batch_norm_relu",
    initialize = function(input_dim,
                          output_dim,
                          kernel_size,
                          padding = 0L) {
        self$block <- torch::nn_sequential(
            torch::nn_batch_norm1d(num_features = input_dim),
            torch::nn_conv1d(
                in_channels = input_dim,
                out_channels = output_dim,
                kernel_size = kernel_size,
                padding = padding
            ),
            torch::nn_batch_norm1d(num_features = output_dim),
            torch::nn_relu()
        )
    },
    forward = function(x) {
        self$block(x)
    }
)
#' @title Torch module for Conv1D + Batch Norm
#' @name .torch_conv1D_batch_norm
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch conv1d module composed of:
#' (a) 1d convolution; (b) batch normalization.
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#' @param kernel_size       Size of 1D convolutional kernel.
#' @param padding           Padding added to both sides of the input.
#'
#' @return A conv1D tensor block.
#'
# module for 1D convolution with batch normalization and dropout
.torch_conv1D_batch_norm <- torch::nn_module(
    classname = "conv1D_batch_norm",
    initialize = function(input_dim,
                          output_dim,
                          kernel_size,
                          padding = 0L) {
        self$block <- torch::nn_sequential(
            torch::nn_conv1d(
                in_channels = input_dim,
                out_channels = output_dim,
                kernel_size = kernel_size,
                padding = padding
            ),
            torch::nn_batch_norm1d(num_features = output_dim)
        )
    },
    forward = function(x) {
        self$block(x)
    }
)

#' @title Torch module for linear MLP
#' @name .torch_linear_batch_norm_relu_dropout
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch module composed of; (a) linear transformation;
#' (b) batch normalization; (c) relu activation; (d) dropout
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#' @param dropout_rate      Dropout rate for linear module.
#'
#' @return A linear tensor block.
#'

# module for linear transformation with batch normalization and dropout
.torch_linear_batch_norm_relu_dropout <- torch::nn_module(
    classname = "torch_linear_batch_norm_relu_dropout",
    initialize = function(input_dim,
                          output_dim,
                          dropout_rate) {
        self$block <- torch::nn_sequential(
            torch::nn_linear(
                in_features = input_dim,
                out_features = output_dim
            ),
            torch::nn_batch_norm1d(
                num_features = output_dim
            ),
            torch::nn_relu(),
            torch::nn_dropout(
                p = dropout_rate
            )
        )
    },
    forward = function(x) {
        self$block(x)
    }
)
#' @title Torch module for linear transformation with relu activation and
#' dropout
#' @name .torch_linear_relu_dropout
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch module composed of; (a) linear transformation;
#' (b) relu activation; (c) dropout
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#' @param dropout_rate      Dropout rate for linear module.
#'
#' @return A linear tensor block.
#'
#
.torch_linear_relu_dropout <- torch::nn_module(
    classname = "torch_linear_relu_dropout",
    initialize = function(input_dim,
                          output_dim,
                          dropout_rate) {
        self$block <- torch::nn_sequential(
            torch::nn_linear(input_dim, output_dim),
            torch::nn_relu(),
            torch::nn_dropout(dropout_rate)
        )
    },
    forward = function(x) {
        self$block(x)
    }
)
#' @title Torch module for linear MLP
#' @name .torch_batch_norm_linear
#'
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}

#' @keywords internal
#' @noRd
#' @description Defines a torch module composed of: (a) batch normalization; (b) linear transformation;
#'
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#'
#' @return A linear tensor block.
#'

# module for linear transformation with batch normalization and relu activation
.torch_batch_norm_linear <- torch::nn_module(
    classname = "torch_batch_norm_linear",
    initialize = function(input_dim,
                          output_dim) {
        self$block <- torch::nn_sequential(
            torch::nn_batch_norm1d(
                num_features = input_dim
            ),
            torch::nn_linear(
                in_features = input_dim,
                out_features = output_dim
            )
        )
    },
    forward = function(x) {
        self$block(x)
    }
)
#' @title Torch module for linear MLP
#' @name .torch_linear_batch_norm_relu
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a torch module composed of; (a) linear transformation;
#' (b) batch normalization; (c) relu activation
#'
#' @param input_dim         Input dimension of neural net.
#' @param output_dim        Output dimension of neural net.
#'
#' @return A linear tensor block.
#'

# module for linear transformation with batch normalization and relu activation
.torch_linear_batch_norm_relu <- torch::nn_module(
    classname = "torch_linear_batch_norm_relu",
    initialize = function(input_dim,
                          output_dim) {
        self$block <- torch::nn_sequential(
            torch::nn_linear(
                in_features = input_dim,
                out_features = output_dim
            ),
            torch::nn_batch_norm1d(
                num_features = output_dim
            ),
            torch::nn_relu()
        )
    },
    forward = function(x) {
        self$block(x)
    }
)
#' @title Torch module for linear MLP
#' @name .torch_multi_linear_batch_norm_relu
#'
#' @author Charlotte Pelletier, \email{charlotte.pelletier@@univ-ubs.fr}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Defines a set of torch modules composed of:
#' (a) linear transformation; (b) batch normalization; (c) relu activation
#'
#' @param input_dim         Input dimension of neural net.
#' @param hidden_dims       Hidden dimensions of neural net.
#'
#' @return A linear tensor block.
#'
.torch_multi_linear_batch_norm_relu <- torch::nn_module(
    classname = "torch_multi_linear_batch_norm_relu",
    initialize = function(input_dim, hidden_dims) {
        tensors <- list()
        # input layer
        tensors[[1L]] <- .torch_linear_batch_norm_relu(
            input_dim = input_dim,
            output_dim = hidden_dims[[1L]]
        )
        # if hidden layers is a vector then we add those layers
        if (length(hidden_dims) > 1L) {
            for (i in 2L:length(hidden_dims)) {
                tensors[[length(tensors) + 1L]] <-
                    .torch_linear_batch_norm_relu(
                        input_dim  = hidden_dims[[i - 1L]],
                        output_dim = hidden_dims[[i]]
                    )
            }
        }
        # create a sequential module that calls the layers in the same order.
        self$model <- torch::nn_sequential(!!!tensors)
    },
    forward = function(x) {
        self$model(x)
    }
)
#' @title Verify if GPU classification is available
#' @name .torch_gpu_classification
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @description Find out if CUDA or MPS are available.
#' Forces the CPU pipeline if environment variable
#' SITS_FORCE_CPU is set to TRUE.
#'
#' @return TRUE/FALSE
.torch_gpu_classification <- function() {
    .torch_gpu_available()
}

#' @title Verify if GPU processing is available
#' @name .torch_gpu_available
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @description Find out if CUDA or MPS are available.
#' Forces CPU processing if environment variable SITS_FORCE_CPU is TRUE.
#'
#' @return TRUE/FALSE
.torch_gpu_available <- function() {
    if (!.torch_is_functional()) {
        return(FALSE)
    }
    # Blank/unset means "let the hardware decide": only an explicit
    # 'TRUE' forces the CPU pipeline.
    force_cpu <- Sys.getenv("SITS_FORCE_CPU", unset = "FALSE")
    if (force_cpu == "TRUE") {
        return(FALSE)
    }
    .torch_cuda_enabled() || .torch_mps_enabled()
}

#' @title Verify if CUDA is available
#' @name .torch_cuda_enabled
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @description Find out if CUDA is enabled
#'
#' @param ml_model   ML model
#'
#' @return TRUE/FALSE
#'
.torch_cuda_enabled <- function() {
    torch::cuda_is_available()
}
#' @title Verify if MPS is available
#' @name .torch_mps_enabled
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @keywords internal
#' @noRd
#' @description Tells if torch can use the GPU of an Apple machine (MPS).
#' @return TRUE/FALSE
.torch_mps_enabled <- function() {
    torch::backends_mps_is_available()
}
#' @title Use GPU or CPU training?
#' @name .torch_cpu_train
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @description Uses CPU or GPU for torch models depending on
#' availability; SITS_FORCE_CPU=TRUE trains on the CPU.
#'
#' @return TRUE/FALSE
.torch_cpu_train <- function() {
    !.torch_gpu_available()
}
#' @title Can the torch threads change in this process?
#' @name .torch_threads_settable
#' @keywords internal
#' @noRd
#' @description Without OpenMP (macOS builds) torch uses its own thread
#'   pool, which keeps the first number of threads and only warns on a
#'   new one.
#' @return TRUE/FALSE
.torch_threads_settable <- function() {
    torch::backends_openmp_is_available()
}
#' @title Set the CPU threads of torch in this process
#' @name .torch_set_threads
#' @keywords internal
#' @noRd
#' @description Sets the torch threads to \code{threads}, or to the CPUs
#'   available to the process (\code{.parallel_cores()}) when
#'   \code{threads} is NULL. Does nothing when torch is not functional
#'   or when its threads cannot change (\code{.torch_threads_settable()}).
#' @param threads Number of threads (integer, or NULL).
#' @return The previous number of threads, to be passed back on exit;
#'   NULL when nothing was set, so the restore does nothing either.
.torch_set_threads <- function(threads = NULL) {
    if (!.torch_is_functional() || !.torch_threads_settable()) {
        return(invisible(NULL))
    }
    old_threads <- torch::torch_get_num_threads()
    torch::torch_set_num_threads(
        if (is.null(threads)) .parallel_cores() else as.integer(threads)
    )
    invisible(old_threads)
}

#' @title Restore torch model from closure
#' @name .torch_model_restore
#' @keywords internal
#' @noRd
#' @description Restore a serialized torch model stored in a model closure.
#' @param ml_model A sits model closure.
#'
#' @return A restored torch model, or `NULL` if `torch_model` is not found.
.torch_model_restore <- function(ml_model) {
    if (!.ml_is_torch_model(ml_model)) {
        return(NULL)
    }

    env <- environment(ml_model)
    torch_model <- env[["torch_model"]]

    torch_model$model <- .torch_unserialize_model(
        model = torch_model$model,
        raw = env[["serialized_model"]]
    )

    env[["torch_model"]] <- torch_model

    torch_model
}

#' @title Send model to a given device
#' @name .torch_model_restore
#' @keywords internal
#' @noRd
#' @description Restore a serialized torch model stored in a model closure.
#' @param ml_model A sits model closure.
#'
#' @return Send model either to cuda or mps devices.
.torch_model_to_device <- function(ml_model) {
    if (!.ml_is_torch_model(ml_model)) {
        return(invisible(NULL))
    }
    torch_model <- .ml_model(ml_model)
    if (torch::cuda_is_available()) {
        torch_model$model <- torch_model$model$to(device = "cuda")
    } else if (torch::backends_mps_is_available()) {
        torch_model$model <- torch_model$model$to(device = "mps")
    }
    env <- environment(ml_model)
    env[["torch_model"]] <- torch_model
    invisible(NULL)
}

#' @title Verify if torch package is installed
#' @name .torch_package_is_installed
#' @keywords internal
#' @noRd
#' @description Verify if \code{torch} package is installed but without
#'   loading it.
#'
#' @return A logical value
.torch_package_is_installed <- function() {
    .try(find.package("torch"), .default = "") != ""
}

#' @title Verify if torch is functional
#' @name .torch_is_functional
#' @keywords internal
#' @noRd
#' @description Verify if the torch package and its native dependencies are
#'   installed and loadable without triggering their automatic installation.
#'
#' @return A logical value
.torch_is_functional <- function() {
    if (!.torch_package_is_installed()) {
        return(FALSE)
    }
    # Prevent torch from automatically installing LibTorch and Lantern
    torch_install <- Sys.getenv("TORCH_INSTALL", unset = NA_character_)
    Sys.setenv(TORCH_INSTALL = "0")
    on.exit(
        if (is.na(torch_install)) {
            Sys.unsetenv("TORCH_INSTALL")
        } else {
            Sys.setenv(TORCH_INSTALL = torch_install)
        }
    )
    .try(.torch_native_is_installed(), .default = FALSE)
}

#' @title Verify if torch native dependencies are installed
#' @name .torch_native_is_installed
#' @keywords internal
#' @noRd
#' @description Call the torch installation check after automatic installation
#'   has been disabled by the caller.
#'
#' @return A logical value
.torch_native_is_installed <- function() {
    # the first `torch::` call loads torch, whose .onLoad draws
    .rng_protect(
        suppressMessages(
            suppressWarnings(isTRUE(torch::torch_is_installed()))
        )
    )
}
