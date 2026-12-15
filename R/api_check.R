#' @title Check functions
#'
#' @name check_functions
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @description
#' Functions used to check parameters in a systematic way.
#'
#' @param caller        A \code{character} value with the caller name.
#' @param x             Any object that will be evaluated.
#' @param local_msg     A \code{character} with the generic error message that
#' will be shown inside parenthesis.
#' @param msg           A \code{character} with the error message that will be
#' shown as the main message to the user.
#' @param is_named      A \code{logical} indicating if the check permits unnamed
#' list.
#' @param len_min       A \code{numeric} indicating the minimum length of vector
#' or list users provides for functions. Default is \code{0}.
#' @param len_max       A \code{numeric} indicating the maximum length of vector
#' or list users provides for functions. Default is \code{2^31}.
#' @param fn_check      A \code{function} used to test each element of an
#' object.
#' @param is_integer    A \code{logical} indicating if the value should be
#' integer.
#' @param allow_na      A \code{logical} indicating if the check permits empty
#' NA values. Default is FALSE.
#' @param allow_null    A \code{logical} indicating if the check permits empty
#' NULL values. Default is FALSE.
#' @param min           A atomic \code{vector} of numeric indicating the
#' inclusive minimum value that the user can provide in function parameter.
#' Only works for numeric check. By default it is \code{-Inf}.
#' @param max           A atomic \code{vector} of numeric indicating the
#' inclusive maximum value that the user can provide in function parameter.
#' Only works for numeric check. By default it is \code{Inf}.
#' @param exclusive_min A atomic \code{vector} of numeric indicating the
#' exclusive minimum value that the user can provide in function parameter.
#' Only works for numeric check. By default it is \code{-Inf}.
#' @param exclusive_max A atomic \code{vector} of numeric indicating the
#' exclusive maximum value that the user can provide in function parameter.
#' Only works for numeric check. By default it is \code{Inf}.
#' @param allow_empty   A \code{logical} indicating if the check permits empty
#' list. Default is TRUE.
#' @param regex         A \code{character} value with regular expression to be
#' evaluated against data.
#' @param len_min       A \code{numeric} indicating the minimum length of vector
#' or list users provides for functions. Default is \code{0}.
#' @param len_max     A \code{numeric} indicating the maximum length of vector
#' or list users provides for functions. Default is \code{2^31}.
#' @param within        A \code{character} vector indicating a set of elements
#' from which \code{x} is a kind of subset. The actual behavior is pointed by
#' \code{discriminator} parameter.
#' @param discriminator A \code{character} value indicating how subset
#' verification will be done (see details).
#' @param contains      A \code{character} vector indicating a set of elements
#' to which \code{x} is a kind of superset. The actual behavior is pointed by
#' \code{discriminator} parameter.
#' @param case_sensitive  A \code{logical} indicating if the check is compared
#' with case sensitive. Default is \code{TRUE}.
#' @param can_repeat    A \code{logical} value indicating if vector \code{x}
#' can have repeated elements or not.
#' @param extensions    A \code{character} vector with all allowed file
#' extensions.
#' @param file_exists   A \code{logical} value indicating if
#'                      the file should exist
#' @param expr          A R \code{expression} to be evaluated.
#' @param show_pks_name A \code{logical} value indicating if
#'                      uninstalled packages can be shown.
#' @param tolerance     A \code{numeric} with the tolerance to be
#' accepted in range test. The default value is NULL.
#' @param ...           Additional parameters for \code{fn_check} function.
#'
#' @return
#' Unless otherwise specified, all checking functions return the same
#' argument as \code{x} if a \code{TRUE} evaluation occurs.
#' @rdname check_functions
#' @noRd
#' @details
#' Error message functions:
#' \itemize{
#' \item{\code{.check_set_caller()} should be used to set the caller name
#' that appears in error messages. Any error raised by a check function
#' will show the caller function in its error message. The caller name will
#' be determined by the last call to this function before error occurs.
#' If no call was made, the first function in the calling stack will be
#' used.
#' }
#' \item{\code{.check_identify_caller()} searches for the caller
#' name to be shown in error messages. The function searches in calling stack
#' if a call to \code{check_set_caller()} was made and returns its value. If
#' no call was found, it returns the first function in calling stack.
#' }
#' }
#'
#' @return Called for side effects
.check_set_caller <- function(caller) {
    envir <- parent.frame()
    if (length(sys.frames()) > 1L) {
        envir <- sys.frame(-1L)
    }
    assign(".check_caller", caller, envir = envir)
}
#' @rdname check_functions
#' @name .check_identify_caller
#' @noRd
#' @return the name of the function that is being tested.
.check_identify_caller <- function() {
    # check calling stack
    for (f in rev(sys.frames())) {
        if (exists(".check_caller", envir = f, inherits = FALSE)) {
            caller <- get(".check_caller", envir = f, inherits = FALSE)
            return(caller)
        }
    }
    # check parent frame
    if (exists(".check_caller", envir = parent.frame())) {
        caller <- get(".check_caller", envir = f)
        return(caller)
    }
    # no caller defined: walk the calling stack from the nearest (most
    # recent) call outward and use the first one whose head is a simple
    # symbol (a function name, e.g. `sits_cube(...)`) as the caller.
    # Fall back to a generic, safe caller name only if no such call
    # can be found in the stack.
    #
    # The innermost frame is always this function's own call (it has a
    # single call site, in .check_that()), so it is skipped to avoid
    # trivially identifying itself as the caller.
    calls <- rev(sys.calls())
    if (length(calls) > 0L) calls <- calls[-1L] # skip the trivial caller
    caller <- "sits"
    for (call in calls) {
        head <- tryCatch(call[[1L]], error = function(e) NULL)
        if (is.symbol(head)) {
            caller <- as.character(head)
            break
        }
    }
    caller
}
#' @rdname check_functions
#' @noRd
#' @details
#'
#' General check functions:
#' \itemize{
#' \item{
#' \code{.check_that()} function checks if the argument in
#' \code{x} is \code{logical} or not. If it is \code{logical}, it will be
#' evaluated as \code{TRUE} if all values are \code{TRUE}, \code{FALSE}
#' otherwise. If the argument is not \code{logical}, it will be evaluated
#' as \code{TRUE} if its length is greater than zero,
#' \code{FALSE} otherwise. If a \code{FALSE} evaluation occurs, an error
#' will be raised.
#' }
#' \item{
#' \code{.check_null()} throws an error if \code{x} argument
#' is \code{NULL}.
#' }
#' \item{
#' \code{.check_na()} throws an error if any element of \code{x}
#' is \code{NA}.
#' }
#' \item{
#' \code{.check_names()} throws an error if \code{x} does not have
#' names and \code{is_named} argument is \code{TRUE} (and vice-versa). This
#' function checks for empty or duplicated names if \code{is_named} is
#' \code{TRUE}.
#' }
#' \item{
#' \code{.check_length()} throws an error if length of \code{x}
#' is out of the range specified by \code{len_min} and \code{len_max}
#' (both inclusive).
#' }
#' \item{
#' \code{.check_apply()} throws an error only if \code{fn_check}
#' function throws an error when applied to each \code{x} element.
#' }
#' \item{
#' \code{.check_lgl_type()} throws an error if \code{x} type is not
#' \code{logical}.
#' }
#' \item{
#' \code{.check_num_type()} throws an error if \code{x}
#' type is not \code{numeric}. Also, an error will be throw if \code{x} values
#' are not \code{integer} and \code{is_integer} parameter is \code{TRUE}.
#' }
#' \item{
#' \code{.check_int_type()} throws an error if \code{x}
#' type is not \code{numeric} with integer values.
#' }
#' \item{
#' \code{.check_chr_type()} throws an error if \code{x}
#' type is not \code{character}.
#' }
#' \item{
#' \code{.check_lst_type()} throws an error if \code{x}
#' type is not \code{list}.
#' }
#' }
#' @keywords internal
#' @noRd
#' @return  Called for side effects
.check_that <- function(x, ...,
                        local_msg = NULL,
                        msg = NULL) {
    # capture the unevaluated expression for a stopifnot()-like fallback
    # message (e.g. "nrow(x) > 0 is not TRUE")
    expr_txt <- paste(deparse(substitute(x)), collapse = " ")
    value <- (is.logical(x) && all(x)) || (!is.logical(x) && length(x) > 0L)
    if (!value) {
        # get caller function name
        caller <- .check_identify_caller()
        # format error message
        if (is.null(msg)) {
            # fall back to a stopifnot()-like message identifying the failed
            # expression instead of throwing a confusing, unrelated "key
            # not found in config" error (which would mask the real check
            # failure) when no message is registered for this caller --
            # e.g. when the caller name could not be reliably identified
            # (see .check_identify_caller()).
            msg <- if (.conf_exists("messages", caller)) {
                .conf("messages", caller)
            } else if (length(x) > 1L) {
                paste0(expr_txt, " are not all TRUE")
            } else {
                paste0(expr_txt, " is not TRUE")
            }
        }
        # include local message if available
        if (is.null(local_msg)) {
            msg <- paste0(caller, ": ", msg)
        } else {
            msg <- paste0(caller, ": ", local_msg)
        }
        # process message
        stop(msg, call. = FALSE)
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_null <- function(x, ...,
                        local_msg = NULL,
                        msg = NULL) {
    # check that value is not NULL
    .check_that(!is.null(x),
        local_msg = local_msg,
        msg = msg
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_na <- function(x, ..., allow_na = FALSE, local_msg = NULL, msg = NULL) {
    if (!allow_na) {
        .check_that(
            !anyNA(x),
            local_msg = local_msg,
            msg = msg
        )
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_content_data_frame <- function(x, ...,
                                      local_msg = NULL, msg = NULL) {
    .check_set_caller(".check_content_data_frame")
    .check_that(
        nrow(x) > 0L,
        local_msg = local_msg,
        msg = msg
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_names <- function(x, ...,
                         is_named = TRUE,
                         is_unique = TRUE,
                         local_msg = NULL,
                         msg = NULL) {
    # cannot test zero length arguments
    if (.has_not(x)) {
        return(invisible(x))
    }
    if (is_named) {
        .check_that(
            .has(names(x)) && !anyNA(names(x)),
            local_msg = local_msg,
            msg = .conf("messages", ".check_names_is_named")
        )
        if (is_unique) {
            .check_that(
                length(names(x)) == length(unique(names(x))),
                local_msg = local_msg,
                msg = .conf("messages", ".check_names_unique")
            )
        }
    } else {
        .check_that(
            is.null(names(x)),
            local_msg = local_msg,
            msg = .conf("messages", ".check_names_is_unnamed")
        )
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_length <- function(x, ...,
                          len_min = 0L,
                          len_max = 100000L,
                          local_msg = NULL,
                          msg = NULL) {
    .check_that(
        length(x) >= len_min && length(x) <= len_max,
        local_msg = local_msg,
        msg = msg
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_apply <- function(x, fn_check, ..., local_msg = NULL, msg = NULL) {
    .check_that(
        is.function(fn_check),
        local_msg = local_msg,
        msg = msg
    )
    # check all elements
    lapply(x, fn_check, ...)
}
#' @rdname check_functions
#'
#' @description
#' Internal check functions. These functions are used internally
#' to check if the parameters passed by other check functions are valid.
#'
#' \itemize{
#' \item{
#' \code{.check_lgl_type()} checks for \code{logical} values.
#' }
#' \item{
#' \code{.check_num_type()} checks for \code{numeric} values and its range (if
#' either \code{min}, \code{max}, \code{exclusive_min}, or \code{exclusive_max}
#' parameters are defined). It also checks \code{integer} values
#' (if \code{is_integer=TRUE}).
#' }
#' \item{
#' \code{.check_chr_type()} checks for \code{character} and empty strings (if
#' \code{allow_empty=FALSE}). It also checks strings through regular
#' expression (if \code{regex} parameter is defined).
#' }
#' \item{
#' \code{.check_lst_type()} checks for \code{list} type. By default, checks if
#' the list is named. Additionally, a function can be passed to
#' \code{fn_check} parameter to check its elements. This enables to pass
#' other checking functions like \code{.check_num()} to verify the type of
#' its elements. In this case, extra parameters can be passed by \code{...}.
#' }
#' }
#' @keywords internal
#' @noRd
.check_lgl_type <- function(x, ...,
                            local_msg = NULL,
                            msg = NULL) {
    .check_that(
        is.logical(x),
        local_msg = local_msg,
        msg = msg
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_num_type <- function(x, ...,
                            is_integer = FALSE,
                            local_msg = NULL,
                            msg = NULL) {
    .check_that(
        is.numeric(x),
        local_msg = local_msg,
        msg = msg
    )
    # test integer
    if (is_integer) {
        # if length is zero there is nothing to check
        if (.has_not(x)) {
            return(invisible(x))
        }
        .check_that(
            is.numeric(x) && all(x == suppressWarnings(as.integer(x))),
            local_msg = local_msg,
            msg = msg
        )
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_date_type <- function(x, ...,
                             local_msg = NULL,
                             msg = NULL) {
    .check_that(
        lubridate::is.Date(x),
        local_msg = local_msg,
        msg = msg
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_chr_type <- function(x, ...,
                            local_msg = NULL,
                            msg = NULL) {
    .check_that(
        is.character(x),
        local_msg = local_msg,
        msg = msg
    )
}

#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_lst_type <- function(x, ...,
                            local_msg = NULL,
                            msg = NULL) {
    .check_that(
        is.list(x),
        local_msg = local_msg,
        msg = msg
    )
}
#' @rdname check_functions
#'
#' @details
#' Combined check functions. These function combine some checks mentioned
#' above in one place. In general, these functions can check for \code{NA}
#' (if \code{allow_na=FALSE}), for value length (if either \code{len_min}
#' and \code{len_max} are defined - for \code{list} the parameters are
#' \code{len_min} and \code{len_max}, respectively), for \code{NULL} value
#' (if \code{allow_null=FALSE}), and for names (if \code{is_named} is
#' \code{TRUE} or \code{FALSE}). Depending on specific type, the functions
#' also check for:
#'
#' \itemize{
#' \item{
#' \code{.check_lgl()} checks for \code{logical} values.
#' }
#' \item{
#' \code{.check_num()} checks for \code{numeric} values and its range (if
#' either \code{min}, \code{max}, \code{exclusive_min}, or \code{exclusive_max}
#' parameters are defined). It also checks \code{integer} values
#' (if \code{is_integer=TRUE}).
#' }
#' \item{
#' \code{.check_chr()} checks for \code{character} type and empty strings (if
#' \code{allow_empty=FALSE}). It also checks strings through regular
#' expression (if \code{regex} parameter is defined).
#' }
#' \item{
#' \code{.check_lst()} checks for \code{list} type. By default, it checks if
#' the list is named. Additionally, a function can be passed to
#' \code{fn_check} parameter to check its elements. This enables to pass
#' other checking functions like \code{.check_num()} to verify the type of
#' its elements. In this case, extra parameters can be passed by \code{...}.
#' }
#' }
#' @keywords internal
#' @noRd
.check_lgl <- function(x, ...,
                       allow_na = FALSE,
                       len_min = 0L,
                       len_max = 100000L,
                       allow_null = FALSE,
                       is_named = FALSE,
                       local_msg = NULL,
                       msg = NULL) {
    # check for NULL and exit if it is allowed
    if (allow_null && is.null(x)) {
        return(invisible(x))
    }
    # check NULL
    .check_null(x, local_msg = local_msg, msg = msg)
    # check type
    .check_lgl_type(x, local_msg = local_msg, msg = msg)
    # check length
    .check_length(x,
        len_min = len_min, len_max = len_max,
        local_msg = local_msg, msg = msg
    )
    # check NA
    if (!allow_na) {
        .check_na(x, local_msg = local_msg, msg = msg)
    }
    # check names
    .check_names(x, is_named = is_named, local_msg = local_msg, msg = msg)
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_num <- function(x, ...,
                       allow_na = FALSE,
                       min = -Inf,
                       max = Inf,
                       exclusive_min = -Inf,
                       exclusive_max = Inf,
                       len_min = 0L,
                       len_max = 100000L,
                       allow_null = FALSE,
                       is_integer = FALSE,
                       is_named = FALSE,
                       is_odd = FALSE,
                       tolerance = 0.0,
                       local_msg = NULL,
                       msg = NULL) {
    # check for NULL and exit if it is allowed
    if (allow_null && is.null(x)) {
        return(invisible(x))
    }
    # check NULL
    .check_null(x, local_msg = local_msg, msg = msg)
    # check type
    .check_num_type(x,
        is_integer = is_integer,
        local_msg = local_msg, msg = msg
    )
    # check length
    .check_length(x,
        len_min = len_min, len_max = len_max,
        local_msg = local_msg, msg = msg
    )
    # check NA
    .check_na(x,
        allow_na = allow_na,
        local_msg = local_msg, msg = msg
    )
    # check names
    .check_names(x,
        is_named = is_named,
        local_msg, msg = msg
    )
    # check range
    .check_num_min_max(
        x = x,
        min = min,
        max = max,
        exclusive_min = exclusive_min,
        exclusive_max = exclusive_max,
        tolerance = tolerance,
        local_msg = local_msg,
        msg = msg
    )
    if (is_odd) {
        .check_that(x %% 2L != 0L, msg = msg)
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_num_min_max <- function(x, ...,
                               min = -Inf,
                               max = Inf,
                               exclusive_min = -Inf,
                               exclusive_max = Inf,
                               tolerance = 0.0,
                               local_msg = NULL,
                               msg = NULL) {
    # pre-condition
    .check_num_type(min, local_msg = local_msg, msg = msg)
    .check_num_type(max, local_msg = local_msg, msg = msg)
    .check_num_type(exclusive_min, local_msg = local_msg, msg = msg)
    .check_num_type(exclusive_max, local_msg = local_msg, msg = msg)
    .check_num_type(x = tolerance, local_msg = local_msg, msg = msg)

    # remove NAs before check to test tolerance
    x <- x[!is.na(x)]
    # adjust min and max to tolerance
    if (!is.null(tolerance)) {
        min <- min - tolerance
        max <- max + tolerance
        exclusive_min <- exclusive_min - tolerance
        exclusive_max <- exclusive_max + tolerance
    }
    # min and max checks
    if (min == max) {
        .check_that(
            all(x == min),
            local_msg = local_msg,
            msg = paste0("value should be ", min)
        )
    }
    .check_that(
        all(x >= min),
        local_msg = local_msg,
        msg = paste0("value should be >= ", min)
    )
    .check_that(
        all(x <= max),
        local_msg = local_msg,
        msg = paste0("value should be <= ", max)
    )
    # exclusive_min and exclusive_max checks
    if (is.finite(exclusive_min)) {
        .check_that(
            all(x > exclusive_min),
            local_msg = local_msg,
            msg = paste0("value should be > ", exclusive_min)
        )
    }
    if (is.finite(exclusive_max)) {
        .check_that(
            all(x < exclusive_max),
            local_msg = local_msg,
            msg = paste0("value should be < ", exclusive_max)
        )
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_chr <- function(x, ...,
                       allow_na = FALSE,
                       allow_empty = TRUE,
                       allow_duplicate = TRUE,
                       len_min = 0L,
                       len_max = 100000L,
                       allow_null = FALSE,
                       is_named = FALSE,
                       has_unique_names = TRUE,
                       regex = NULL,
                       local_msg = NULL,
                       msg = NULL) {
    # check for null and exit if it is allowed
    if (allow_null && is.null(x)) {
        return(invisible(x))
    }
    # check NULL
    .check_null(x, local_msg = local_msg, msg = msg)
    # check type
    .check_chr_type(x, local_msg = local_msg, msg = msg)
    # check length
    .check_length(x,
        len_min = len_min, len_max = len_max,
        local_msg = local_msg, msg = msg
    )
    # check NA
    if (!allow_na) {
        .check_na(x, local_msg = local_msg, msg = msg)
    }
    # check empty
    if (!allow_empty) {
        .check_that(
            all(nchar(x[!is.na(x)]) > 0L),
            local_msg = local_msg,
            msg = msg
        )
    }
    # check duplicate
    if (!allow_duplicate) {
        .check_that(
            anyDuplicated(x) == 0L,
            local_msg = local_msg,
            msg = msg
        )
    }
    # check names
    .check_names(
        x,
        is_named = is_named,
        is_unique = has_unique_names,
        local_msg = local_msg,
        msg = msg
    )
    # check regular expression pattern
    if (!is.null(regex)) {
        .check_that(
            all(grepl(pattern = regex, x = x)),
            local_msg = local_msg,
            msg = msg
        )
    }
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_lst <- function(x, ...,
                       len_min = 0L,
                       len_max = 100000L,
                       allow_null = FALSE,
                       is_named = TRUE,
                       fn_check = NULL,
                       local_msg = NULL,
                       msg = NULL) {
    # check for null and exit if it is allowed
    if (allow_null && is.null(x)) {}
    # check NULL
    .check_null(x, local_msg = local_msg, msg = msg)
    # check type
    .check_lst_type(x, local_msg = local_msg, msg = msg)
    # check length
    .check_length(x,
        len_min = len_min, len_max = len_max,
        local_msg = local_msg, msg = msg
    )
    # check names
    .check_names(x, is_named = is_named, local_msg = local_msg, msg = msg)
    # check using function
    if (!is.null(fn_check)) {
        .check_apply(x,
            fn_check = fn_check,
            local_msg = local_msg, msg = msg, ...
        )
    }
}
#' @rdname check_functions
#'
#' @details
#' Subset check functions. Two functions are provided to check for
#' subset elements in \code{character} vectors. These functions are the
#' symmetrical equivalent to each other, but the error messages are different.
#' For the \code{.check_chr_within()}, the error message focus on the
#' \code{within} values. For the \code{.check_chr_contains()}, the error
#' message focus on the \code{contains} values. The verification is done
#' accordingly to the \code{discriminator} parameter, that can be:
#' \code{one_of}, \code{any_of}, \code{all_of}, \code{none_of}, or
#' \code{exactly}.
#'
#' \itemize{
#' \item{
#' \code{.check_chr_within()} throws an error if provided \code{within} vector
#' does not correspond to the \code{discriminator} with respect to \code{x}
#' parameter (e.g. "one of x within...", "all of x within...).
#' \code{one_of}: only one value (can it repeat?) of \code{x} appears
#' in \code{within} vector. \code{any_of}: at least one value (can it
#' repeat?) of \code{x} appears in \code{within} vector. \code{all_of}
#' (default): all values (can it repeat?) of \code{x} appears in \code{within}
#' vector. \code{none_of}: no value of \code{x} is in \code{within} vector.
#' \code{exactly}: value of \code{x} (can it repeat?) is equal to
#' \code{within} vector.
#' }
#' \item{
#' \code{.check_chr_contains()} throws an error if provided \code{x}
#' vector does not correspond to the \code{discriminator} with respect to
#' \code{contains} parameter (e.g. "x contains one of...",
#' "x contains all of..."). \code{one_of}: only one value (can it repeat?) of
#' \code{contains} appears in \code{x} vector. \code{any_of}: at least one
#' value (can it repeat?) of \code{contains} appears in \code{x} vector.
#' \code{all_of} (default): all values (can it repeat?) of \code{contains}
#' appears in \code{x} vector. \code{none_of}: no value of \code{contains} is
#' in \code{x} vector. \code{exactly}: value of \code{contains} is exactly
#' (can it repeat?) equal to \code{x}.
#' }
#' }
#' @keywords internal
#' @noRd
.check_chr_within <- function(x,
                              within, ...,
                              case_sensitive = TRUE,
                              discriminator = "all_of",
                              can_repeat = TRUE,
                              msg = NULL) {
    # check parameter name
    param_x <- deparse(substitute(x, environment()))
    # make default message
    local_msg_x <- .message_invalid_param(param_x)

    # check within name
    param_w <- deparse(substitute(within, environment()))
    # make default message
    local_msg_w <- .message_invalid_param(param_w)

    # pre-condition
    .check_chr(
        within,
        len_min = 1L,
        local_msg = local_msg_w,
        msg = msg
    )
    # check parameters
    .check_discriminator(discriminator)
    # check type
    .check_chr_type(x, local_msg = local_msg_x, msg = msg)
    # check for repeated values
    if (!can_repeat) {
        .check_that(
            length(x) == length(unique(x)),
            local_msg = local_msg_x,
            msg = msg
        )
    }
    # simplify
    x <- unique(x)
    within <- unique(within)
    # transform inputs to verify without case sensitive
    if (!case_sensitive) {
        x <- tolower(x)
        within <- tolower(within)
    }
    # check discriminator
    switch(discriminator,
        one_of = .check_that(
            sum(x %in% within) == 1L,
            local_msg = local_msg_x,
            msg = msg
        ),
        any_of = .check_that(
            any(x %in% within),
            local_msg = local_msg_x,
            msg = msg
        ),
        all_of = .check_that(
            all(x %in% within),
            local_msg = local_msg_x,
            msg = msg
        ),
        none_of = .check_that(
            !any(x %in% within),
            local_msg = local_msg_x,
            msg = msg
        ),
        exactly = .check_that(
            all(x %in% within) && all(within %in% x),
            local_msg = local_msg_x,
            msg = msg
        )
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_chr_contains <- function(x,
                                contains, ...,
                                case_sensitive = TRUE,
                                discriminator = "all_of",
                                can_repeat = TRUE,
                                msg = NULL) {
    # check parameter name
    var_x <- deparse(substitute(x, environment()))
    # make default message for param
    local_msg_x <- .message_invalid_param(var_x)
    # check type
    .check_chr_type(x, local_msg = local_msg_x)
    # check contains name
    var_cont <- deparse(substitute(contains, environment()))
    # make default message for param
    local_msg_cont <- .message_invalid_param(var_cont)
    # pre-condition
    .check_that(.has(contains), local_msg = local_msg_cont)
    # check discriminators
    .check_discriminator(discriminator)
    # check for repeated values
    if (!can_repeat) {
        .check_that(
            length(contains) == length(unique(contains)),
            local_msg = local_msg_cont,
            msg = msg
        )
    }
    # simplify
    x <- unique(x)
    contains <- unique(contains)
    # transform inputs to lower case
    if (!case_sensitive) {
        x <- tolower(x)
        contains <- tolower(contains)
    }
    # check discriminator
    switch(discriminator,
        one_of = .check_that(
            sum(contains %in% x) == 1L,
            local_msg = local_msg_x,
            msg = msg
        ),
        any_of = .check_that(
            any(contains %in% x),
            local_msg = local_msg_x,
            msg = msg
        ),
        all_of = .check_that(
            all(contains %in% x),
            local_msg = local_msg_x,
            msg = msg
        ),
        none_of = .check_that(
            !any(contains %in% x),
            local_msg = local_msg_x,
            msg = msg
        ),
        exactly = .check_that(
            all(contains %in% x) && all(x %in% contains),
            local_msg = local_msg_x,
            msg = msg
        )
    )
}
#' @rdname check_functions
#'
#' @details
#' Special checking function:
#'
#' \itemize{
#' \item{
#' \code{.check_file()} throws an error if provided value is not a valid and
#' existing file path.
#' }
#' }
#' @keywords internal
#' @noRd
.check_file <- function(x, ...,
                        extensions = NULL,
                        file_exists = TRUE,
                        local_msg = NULL,
                        msg = NULL) {
    # check parameter name
    parameter_name <- deparse(substitute(x, environment()))
    # make default message for param
    local_msg <- .message_invalid_param(parameter_name)

    # file extension
    ext_file <- function(x) {
        gsub(
            pattern = "[^?]+\\.([^?/.]+).*$",
            replacement = "\\1",
            basename(x)
        )
    }
    if (is.null(msg)) {
        # check parameter
        .check_chr(
            x,
            allow_na = FALSE,
            allow_empty = FALSE,
            len_min = 1L,
            allow_null = FALSE,
            local_msg = local_msg,
            msg = msg
        )
    }
    # check extension
    if (!is.null(extensions)) {
        extension <- ext_file(x)
        .check_that(extension %in% extensions,
            local_msg = local_msg
        )
    }
    if (file_exists) {
        existing_files <- file.exists(x)
        existing_dirs <- dir.exists(x)
        .check_that(
            all(existing_files | existing_dirs),
            local_msg = local_msg,
            msg = paste(
                .conf("messages", ".check_file_missing"),
                paste0("'", x[!existing_files], "'", collapse = ", ")
            )
        )
    } else {
        .check_that(
            x = suppressWarnings(file.create(x)),
            local_msg = local_msg,
            msg = .conf("messages", ".check_file_writable")
        )
    }
    invisible(x)
}
#' @title Check environment variable
#' @name .check_env_var
#' @description
#' \code{.check_env_var()} throws an error if provided environment variable is
#' not existing.
#' @keywords internal
#' @noRd
#' @return Called for side effects.
.check_env_var <- function(x, ...,
                           local_msg = NULL,
                           msg = NULL) {
    # check parameter name
    parameter_name <- deparse(substitute(x, environment()))
    # make default message for param
    local_msg <- .message_invalid_param(parameter_name)
    # check env var exists
    .check_that(nchar(Sys.getenv(x)) > 0L, local_msg = local_msg)
    invisible(x)
}
#' @title Check warning
#' @name .check_warn
#' @description
#' Converts an error raised by an R expression in
#' \code{expr} parameter into a warning message
#' @param  expr   R expression
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_warn <- function(expr) {
    result <- tryCatch(
        {
            expr
        },
        error = function(e) {
            warning(e[["message"]], call. = FALSE)
        }
    )
    invisible(result)
}
#' @title Check error
#' @name .check_error
#' @description
#' captures any error raised by an R expression in
#' \code{expr} parameter, and shows a personalized message.
#'
#' @param  expr   R expression
#' @param  ...    Other parameters
#' @param  msg Error message
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_error <- function(expr, ...,
                         msg = NULL) {
    tryCatch(
        {
            expr
        },
        error = function(e) {
            .check_that(FALSE, local_msg = e[["message"]], msg = msg)
        }
    )
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_na_null_parameter <- function(x, ...) {
    # check for NA
    .check_na_parameter(x)
    # check for NULL
    .check_null_parameter(x)
    invisible(x)
}
#' @rdname check_functions
#' @name .check_null_parameter
#' @param  x   parameter to be checked
#' @keywords internal
#' @noRd
.check_null_parameter <- function(x, ..., msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    local_msg <- paste("NULL value not allowed for", param)
    # check that value is not NULL
    .check_that(
        !is.null(x),
        local_msg = local_msg,
        msg = msg
    )
    invisible(x)
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_na_parameter <- function(x, ..., allow_na = FALSE, msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    local_msg <- paste("NA value not allowed for", param)
    if (!allow_na) {
        .check_that(
            !anyNA(x),
            local_msg = local_msg,
            msg = msg
        )
    }
    invisible(x)
}
#' @title Check is numerical parameter is valid using reasonable defaults
#' @name .check_num_parameter
#' @param  x   parameter to be checked
#' @param  min minimum value
#' @param  max maximum value
#' @param  len_min minimum length of vector
#' @param  len_max maximum length of vector
#' @param  allow_na   allow NA?
#' @param  exclusive_min  is there an exclusive minimum?
#' @param  tolerance tolerance for equality comparison
#' @param  msg Error message
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_num_parameter <- function(x,
                                 min = -Inf,
                                 max = Inf,
                                 len_min = 1L,
                                 len_max = 1L,
                                 allow_na = FALSE,
                                 allow_null = FALSE,
                                 is_named = FALSE,
                                 exclusive_min = -Inf,
                                 tolerance = 0.0,
                                 msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    local_msg <- .message_invalid_param(param)
    .check_num(
        x,
        allow_na = allow_na,
        allow_null = allow_null,
        min = min,
        max = max,
        len_min = len_min,
        len_max = len_max,
        exclusive_min = exclusive_min,
        tolerance = tolerance,
        is_named = is_named,
        local_msg = local_msg,
        msg = msg
    )
    invisible(x)
}
#' @title Check is logical parameter is valid
#' @name .check_lgl_parameter
#' @param  x   parameter to be checked
#' @param  len_min minimum length of vector
#' @param  len_max maximum length of vector
#' @param  allow_na     allow NA?
#' @param  allow_null   allow NULL?
#' @param  is_named     is the parameter named?
#' @param  msg Error message
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_lgl_parameter <- function(x,
                                 len_min = 1L, len_max = 1L,
                                 allow_na = FALSE, allow_null = FALSE,
                                 is_named = FALSE,
                                 msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    # make default message
    local_msg <- .message_invalid_param(param)
    .check_lgl(
        x,
        len_min = len_min,
        len_max = len_max,
        allow_na = allow_na,
        allow_null = allow_null,
        is_named = is_named,
        local_msg = local_msg,
        msg = msg
    )
    invisible(x)
}
#' @title Check is date is valid
#' @name .check_date_parameter
#' @param  x   parameter to be checked
#' @param  len_min minimum length of vector
#' @param  len_max maximum length of vector
#' @param  allow_null allow NULL?
#' @param  msg Error message
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_date_parameter <- function(x,
                                  len_min = 1L,
                                  len_max = 1L,
                                  allow_null = FALSE,
                                  msg = NULL) {
    .check_set_caller(".check_date_parameter")
    # Standard regexp of RFC 3339
    pattern_rfc <- "^\\d{4}-\\d{2}-\\d{2}$"
    # check dates are valid
    .check_that(all(grepl(pattern_rfc, x, perl = TRUE)))
    invisible(x)
}

#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_date_min_max <- function(x, ...,
                                min = -Inf,
                                max = Inf,
                                local_msg = NULL,
                                msg = NULL) {
    # pre-condition
    .check_date_type(min, local_msg = local_msg, msg = msg)
    .check_date_type(max, local_msg = local_msg, msg = msg)

    # remove NAs before check to test tolerance
    x <- x[!is.na(x)]
    # min and max checks
    if (min == max) {
        .check_that(
            all(x == min),
            local_msg = local_msg,
            msg = paste0("value should be ", min)
        )
    }
    .check_that(
        all(x >= min),
        local_msg = local_msg,
        msg = paste0("value should be >= ", min)
    )
    .check_that(
        all(x <= max),
        local_msg = local_msg,
        msg = paste0("value should be <= ", max)
    )
}


#' @title Check is integer parameter is valid using reasonable defaults
#' @name .check_int_parameter
#' @param  x   parameter to be checked
#' @param  min minimum value
#' @param  max maximum value
#' @param  len_min minimum length of vector
#' @param  len_max maximum length of vector
#' @param  is_odd  is the value an odd one?
#' @param  allow_null  Allow NULL value?
#' @param  msg Error message
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_int_parameter <- function(x, min = -2147483647L, max = 2147483647L,
                                 len_min = 1L, len_max = 100000L,
                                 is_odd = FALSE, is_named = FALSE,
                                 allow_null = FALSE, msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    # make default message
    local_msg <- .message_invalid_param(param)
    .check_num(
        x,
        allow_na = FALSE,
        allow_null = allow_null,
        min = min,
        max = max,
        len_min = len_min,
        len_max = len_max,
        is_integer = TRUE,
        is_named = is_named,
        is_odd = is_odd,
        local_msg = local_msg,
        msg = msg
    )
    invisible(x)
}
#' @title Check is integer parameter is valid using reasonable defaults
#' @name .check_chr_parameter
#' @param  x   parameter to be checked
#' @param  allow_na allow NA parameter?
#' @param  allow_null allow null parameter?
#' @param  allow_empty allow empty parameter?
#' @param  allow_duplicate allow duplicate parameter?
#' @param  len_min minimum length of vector
#' @param  len_max maximum length of vector
#' @param  is_named is this a named parameter?
#' @param  regex  regular expression to be tested
#' @param  msg message error
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_chr_parameter <- function(x,
                                 len_min = 1L,
                                 len_max = 100000L,
                                 is_named = FALSE,
                                 allow_na = FALSE,
                                 allow_empty = FALSE,
                                 allow_null = FALSE,
                                 allow_duplicate = TRUE,
                                 regex = NULL,
                                 msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    # make default message
    local_msg <- .message_invalid_param(param)
    .check_chr(
        x,
        len_min = len_min,
        len_max = len_max,
        is_named = is_named,
        allow_null = allow_null,
        allow_na = allow_na,
        allow_empty = allow_empty,
        regex = regex,
        local_msg = local_msg,
        msg = msg
    )
    invisible(x)
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_lst_parameter <- function(x, ...,
                                 len_min = 1L,
                                 len_max = 100000L,
                                 allow_null = FALSE,
                                 is_named = TRUE,
                                 fn_check = NULL,
                                 msg = NULL) {
    # check parameter name
    param <- deparse(substitute(x, environment()))
    # make default message
    local_msg <- .message_invalid_param(param)

    # check for null and exit if it is allowed
    if (allow_null && is.null(x)) {
        return(invisible(x))
    }
    # check NULL
    .check_null(x, local_msg = local_msg, msg = msg)
    # check type
    .check_lst_type(x, msg = msg)
    # check length
    .check_length(x,
        len_min = len_min, len_max = len_max,
        local_msg = local_msg, msg = msg
    )
    # check names
    .check_names(x,
        is_named = is_named,
        local_msg = local_msg, msg = msg
    )
    # check using function
    if (!is.null(fn_check)) {
        .check_apply(x,
            fn_check = fn_check,
            local_msg = local_msg, msg = msg, ...
        )
    }
    invisible(x)
}
#' @title Check is period parameter is valid
#' @name .check_period
#' @describeIn Check if a character string is a valid \code{period}.
#' @return called for side effects
#' @noRd
.check_period <- function(period) {
    .check_set_caller(".check_period")
    .check_that(grepl("^P[0-9]+[DMY]$", period))
}
#' @title Check is dates are valid
#' @name .check_dates_timeline
#' @describeIn Check if dates are part of the timeline of an object
#' @param dates    Vector of dates
#' @param tile     Tile
#' @return called for side effects
#' @noRd
.check_dates_timeline <- function(dates, tile) {
    .check_set_caller(".check_dates_timeline")
    # is this a valid date?
    dates <- as.Date(dates)
    .check_that(all(dates %in% .tile_timeline(tile)))
    invisible(dates)
}
#' @title Check is crs parameter is valid
#' @name .check_crs
#' @param  crs Coordinate reference system index.
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_crs <- function(crs) {
    .check_set_caller(".check_crs")
    crs <- suppressWarnings(.try(sf::st_crs(crs), .default = NA))
    .check_that(!is.na(crs))
}
#' @title Check is output_dir parameter is valid using reasonable defaults
#' @name .check_output_dir
#' @param  output_dir  name of output directory
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_output_dir <- function(output_dir) {
    .check_set_caller(".check_output_dir")
    .check_chr(
        x = output_dir,
        allow_na = FALSE,
        allow_null = FALSE,
        allow_empty = FALSE,
        len_min = 1L,
        len_max = 1L
    )
    output_dir <- .file_path_expand(output_dir)
    .check_file(output_dir)
}
#' @title Check is function parameters is valid using reasonable defaults
#' @name .check_function
#' @keywords internal
#' @noRd
#' @param fn a function parameter
#' @return Called for side effects.
.check_function <- function(fn) {
    .check_that(is.function(fn))
}
#' @title Check is expression parameter is valid using reasonable defaults
#' @name .check_expression
#' @param  list_expr expression parameter
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_expression <- function(list_expr) {
    .check_lst(
        list_expr,
        len_min = 1L, len_max = 1L,
        msg = .conf("messages", ".check_expression")
    )
}
#' @title Does the result have the same number of pixels as the input values?
#' @name .check_processed_values
#' @param values a matrix of processed values
#' @param input_pixels number of pixels in input matrix
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_processed_values <- function(values, input_pixels) {
    .check_set_caller(".check_processed_values")
    .check_that(
        !(is.null(nrow(values))) && nrow(values) == input_pixels
    )
}
#' @title Does the result have the same number of labels as the input values?
#' @name .check_processed_labels
#' @param values a matrix of processed values
#' @param n_labels number of labels in input matrix
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_processed_labels <- function(values, n_labels) {
    .check_set_caller(".check_processed_labels")
    .check_that(ncol(values) == n_labels)
}
#' @title Is the batch size used for GPU processing valid?
#' @name .check_batch_size
#' @param batch_size number of rows sent to the GPU in each forward pass
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_batch_size <- function(batch_size) {
    # This is to help users to not create confusion between the train and
    # predict batch sizes, in case of small values we throw an error
    .check_int_parameter(
        batch_size,
        min = .conf("torch_min_batch_size"),
        msg = .conf("messages", ".check_batch_size")
    )
}
#' @title Is the the block size valid?
#' @name .check_block_size
#' @param block_size number of rows and cols to read and written
#' @param data       a data cube.
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_block_size <- function(block_size, cube) {
    if (.has_not(block_size)) {
        return(invisible(NULL))
    }
    # Check block size names
    .check_chr_contains(
        x = names(block_size),
        contains = c("nrows", "ncols"),
        discriminator = "all_of",
        .conf("messages", ".check_block_size")
    )
    # Check the numbers of rows
    .check_int_parameter(
        block_size[["nrows"]],
        min = 2L,
        max = .cube_nrows(cube),
        msg = .conf("messages", ".check_block_size")
    )
    # Check number of cols
    .check_int_parameter(
        block_size[["ncols"]],
        min = 2L,
        max = .cube_ncols(cube),
        msg = .conf("messages", ".check_block_size")
    )
}
#' @title Prepare default message for invalid parameter
#' @title Prepare default message for variable
#' @title Does the input data contain a set of predicted values?
#' @name .check_predicted
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_predicted <- function(data) {
    .check_set_caller(".check_predicted")
    .check_chr_contains(
        x = names(data),
        contains = "predicted"
    )
    .check_chr_within(
        x = .conf("ts_predicted_cols"),
        within = names(data[["predicted"]][[1]])
    )
}
#' @title Does the input data contain a raster cube?
#' @name .check_is_raster_cube
#' @param cube a sits cube to be tested
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_raster_cube <- function(cube) {
    # set caller to show in errors
    .check_set_caller(".check_is_raster_cube")
    .check_that(inherits(cube, "raster_cube"))
}
#' @title Does the input data contain a vector cube?
#' @name .check_is_vector_cube
#' @param cube a sits cube to be tested
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_vector_cube <- function(cube) {
    # set caller to show in errors
    .check_set_caller(".check_is_vector_cube")
    .check_that(inherits(cube, "vector_cube"))
}
#' @title Check if cube is a probs cube
#' @name .check_is_probs_cube
#' @param cube a sits cube to be tested
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_probs_cube <- function(cube) {
    # set caller to show in errors
    .check_set_caller(".check_is_probs_cube")
    .check_that(inherits(cube, "probs_cube"))
}
#' @title Check if cube is a variance cube
#' @name .check_is_variance_cube
#' @param cube a sits cube to be tested
#' @return Called for side effects.
#' @keywords internal
#' @noRd
#'
.check_is_variance_cube <- function(cube) {
    # set caller to show in errors
    .check_set_caller(".check_is_variance_cube")
    .check_that(inherits(cube, "variance_cube"))
}
#' @title Check if cube is a uncert cube
#' @name .check_is_uncert_cube
#' @param cube a sits cube to be tested
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_uncert_cube <- function(cube) {
    .check_set_caller(".check_is_uncert_cube")
    .check_that(inherits(cube, "uncertainty_cube"))
}
#' @title Check if cube is a classified image
#' @name .check_is_class_cube
#' @param cube a sits cube to be tested
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_class_cube <- function(cube) {
    .check_set_caller(".check_is_class_cube")
    .check_that(inherits(cube, "class_cube"))
}
#' @title Check if cube is a results cube
#' @name .check_is_results_cube
#' @param bands bands of the cube
#' @param labels labels of the cube
#' @return  TRUE/FALSE
#' @keywords internal
#' @noRd
.check_is_results_cube <- function(bands, labels) {
    .check_set_caller(".check_is_results_cube")
    .check_that(.has(bands) && all(bands %in% .conf("sits_results_bands")))
    # results cube should have only one band
    .check_that(length(bands) == 1L)

    # is label parameter was provided in labelled cubes?
    if (bands %in% c("probs", "bayes")) {
        .check_chr(
            labels,
            len_min = 1L,
            allow_duplicate = FALSE,
            is_named = TRUE,
            msg = .conf("messages", ".check_is_results_cube_probs")
        )
    }
    # labels should be named in class cubes?
    if (bands == "class") {
        .check_length(
            labels,
            len_min = 2L,
            is_named = TRUE,
            msg = .conf("messages", ".check_is_results_cube_class")
        )
    }
}
#' @title Check that cube is regular
#' @name .check_cube_is_regular
#' @keywords internal
#' @noRd
#' @param cube  datacube
#' @return Called for side effects.
.check_cube_is_regular <- function(cube) {
    .check_set_caller(".check_cube_is_regular")
    .check_that(.cube_is_regular(cube))
}
#' @title Does the input data contain a sits accuracy object?
#' @name .check_is_sits_accuracy
#' @param data a sits accuracy object
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_sits_accuracy <- function(data) {
    .check_set_caller(".check_is_sits_accuracy")
    .check_that(inherits(data, what = "sits_accuracy"))
}
#' @title Does the input data contain a sits model?
#' @name .check_is_sits_model
#' @param model a sits model
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_sits_model <- function(model) {
    .check_set_caller(".check_is_sits_model")
    .check_that(inherits(model, "sits_model"))
    # Check model samples
    samples <- .ml_samples(model)
    .check_samples(samples)
}
#' @title Does the input data contain a sits encoder?
#' @name .check_is_sits_encoder
#' @param model a sits encoder
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_sits_encoder <- function(model) {
    .check_set_caller(".check_is_sits_encoder")
    .check_that(inherits(model, "sits_encoder"))
    # Check model samples
    samples <- .ml_samples(model)
    .check_samples(samples)
}
#' @title Does the input data contain a sits encoder?
#' @name .check_is_encoder_method
#' @param encoder_method a sits encoder
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_is_encoder_method <- function(encoder_method) {
    .check_set_caller(".check_is_sits_encoder")
    # Check if the user passed the right model
    params <- names(as.list(formals(encoder_method)))
    .check_that(!"embedding_dim" %in% params)
    invisible(NULL)
}
#' @title Were any time series retrieved?
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @name .check_samples_retrieved
#' @keywords internal
#' @noRd
#' @param n_retrieved Number of samples retrieved
#' @return Called for side effects.
#' @details
#' Samples with no rows break later, far from the cause. Fail here instead.
#' A partial retrieval is not an error: the samples retrieved are usable.
.check_samples_retrieved <- function(n_retrieved) {
    .check_set_caller(".check_samples_retrieved")
    .check_that(n_retrieved > 0L)
}
#' @title Is the data of a generic neither NULL nor NA?
#' @noRd
#' @param data samples, patterns or a cube
#' @return Called for side effects.
#' @details
#' Generics call it before they dispatch, so the rule follows the class.
.check_data <- function(data) {
    UseMethod(".check_data", data)
}
#' @export
.check_data.default <- function(data) {
    .check_na_null_parameter(data)
}
#' @export
.check_data.patterns <- function(data) {
    # patterns have no location, so NA in the coordinates is expected
    .check_na_null_parameter(data[setdiff(colnames(data), .pattern_no_loc)])
}
#' @title Does the data contain the cols of sample data and is not empty?
#' @noRd
#' @param data a sits tibble
#' @return Called for side effects.
#' @details
#' This function checks if a given data is a valid samples.
.check_samples <- function(data) {
    # set caller to show in errors
    .check_set_caller(".check_samples")
    UseMethod(".check_samples", data)
}
#' @export
.check_samples.sits <- function(data) {
    .check_na_null_parameter(data)
    .check_that(all(.conf("df_sample_columns") %in% colnames(data)))
    .check_content_data_frame(data)
}
#' @export
.check_samples.patterns <- function(data) {
    .check_data(data)
    .check_that(all(.conf("df_sample_columns") %in% colnames(data)))
    .check_content_data_frame(data)
}
#' @export
.check_samples.default <- function(data) {
    if (is.list(data)) {
        class(data) <- c("list", class(data))
        data <- .samples_convert_to_sits(data)
        .check_samples(data)
    }
    stop(.conf("messages", ".check_samples_default"))
}
#' @rdname check_functions
#' @keywords internal
#' @noRd
.check_raster_cube_files <- function(x, ...) {
    .check_set_caller(".check_raster_cube_files")
    # check for data access
    path <- .tile_path(x)
    rast <- tryCatch(
        .raster_open_rast(path),
        error = function(e) {
            NULL
        }
    )
    # GDAL keeps the connection to a remote image after its server closes
    # it, and the exit of R fails writing to it (SIGPIPE)
    if (.file_is_remote(path)) {
        .raster_clear_vsi_cache()
    }
    # return error if data is not accessible
    .check_that(.has(rast))
}
#' @title Does the rules are valid for the given cube?
#' @noRd
#' @param cube a sits probs cube
#' @param rules       Expressions to be evaluated (named list).
#' @return Called for side effects.
.check_reclassify_probs_rules <- function(cube, rules) {
    cube_labels <- .cube_labels(cube)
    # Check if rules are named
    .check_that(
        all(.has_name(rules)),
        msg = .conf("messages", ".recl_probs_rules_named")
    )
    labels_lhs <- names(rules)
    labels_rhs <- unlist(lapply(rules, function(expr) {
        eval(as.list(expr)[[3L]])
    }), use.names = FALSE)
    invalid <- !labels_rhs %in% cube_labels
    # Check for non existent labels
    .check_that(
        !any(invalid),
        msg = sprintf(
            .conf("messages", ".recl_probs_rules_cube"),
            paste(labels_rhs[invalid], collapse = ", ")
        )
    )
    # Check for duplication of LHS labels
    .check_that(!any(duplicated(labels_lhs)),
        msg = .conf("messages", ".recl_probs_rules_dup_lhs")
    )
    # Check for duplication of RHS labels
    .check_that(
        !any(duplicated(labels_rhs)),
        msg = .conf("messages", ".recl_probs_rules_dup_rhs")
    )
    # Check for implicit overwrite of LHS labels
    dropping <- labels_lhs %in% setdiff(cube_labels, labels_rhs)
    .check_that(
        !any(dropping),
        msg = sprintf(
            .conf("messages", ".recl_probs_rules_labels_drop"),
            paste(labels_lhs[dropping], collapse = ", ")
        )
    )
}
#' @title Does input data has time series?
#' @name .check_samples_ts
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_ts <- function(data) {
    .check_set_caller(".check_samples_ts")
    .check_samples(data)
    .check_that("time_series" %in% colnames(data))
    # check there is an Index column
    .check_samples_ts_index(data)
    # check if all samples have the same bands
    .check_samples_ts_bands(data)
}
#' @title Is there an index column in the time series?
#' @name .check_samples_ts_index
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_ts_index <- function(data) {
    .check_set_caller(".check_samples_ts_index")
    # Get unnested time series
    ts_data <- .samples_ts(data)
    # check there is an Index column
    .check_that(x = "Index" %in% colnames(ts_data))
}
#' @title Are the bands in the time series the same?
#' @name .check_samples_ts_bands
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_ts_bands <- function(data) {
    .check_set_caller(".check_samples_ts_bands")
    # check if all samples have the same bands
    n_bands <- unique(lengths(data[["time_series"]]))
    .check_that(length(n_bands) == 1L)
}
#' @title Does input data has embeddings?
#' @name .check_samples_embeddings
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_embeddings <- function(data) {
    .check_set_caller(".check_samples_embeddings")
    .check_samples(data)
    .check_that("time_series" %in% colnames(data))
    # check there is an Index column
    .check_samples_embeddings_index(data)
    # check if all samples have the same bands
    .check_samples_embeddings_bands(data)
    # check if all samples have valid values
    .check_samples_embeddings_range(data)
}
#' @title Is there an index column in the time series?
#' @name .check_samples_embeddings_index
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_embeddings_index <- function(data) {
    .check_set_caller(".check_samples_embeddings_index")
    # Get unnested time series
    ts_data <- .samples_ts(data)
    # check there is an Index column
    .check_that(x = "Index" %in% colnames(ts_data))
}
#' @title Are the bands in the time series the same?
#' @name .check_samples_embeddings_bands
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_embeddings_bands <- function(data) {
    .check_set_caller(".check_samples_embeddings_bands")
    # check if all samples have the same bands
    n_bands <- unique(lengths(data[["time_series"]]))
    .check_that(length(n_bands) == 1L)
}
#' @title Are the values in the time series well-defined(finite)?
#' @name .check_samples_embeddings_range
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_embeddings_range <- function(data) {
    .check_set_caller(".check_samples_embeddings_range")
    # check if all samples have finite values
    has_non_finite <- any(vapply(data[["time_series"]], function(ts) {
        # keep only numeric columns (drops Index automatically)
        num <- ts[, vapply(ts, is.numeric, logical(1)), drop = FALSE]
        x <- as.matrix(num)
        any(!is.finite(x))
    }, logical(1)))

    .check_that(!has_non_finite)
}
#' @title Can the input data be used for training?
#' @name .check_samples_train
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_train <- function(data) {
    .check_set_caller(".check_samples_train")
    .check_samples_ts(data)
    # check that there is no NA in labels
    sample_labels <- .samples_labels(data)
    .check_that(!("NoClass" %in% sample_labels) &&
        !("" %in% sample_labels) &&
        !anyNA(sample_labels))
    # Get unnested time series
    ts <- .ts(data)
    # check there are no NA in distances
    .check_that(!(anyNA(ts)))
    # check samples timeline
    .check_samples_timeline(data)
}
#' @title Can the input data be used for pre-training?
#' @name .check_samples_pre_train
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_pre_train <- function(data) {
    .check_set_caller(".check_samples_train")
    .check_samples_ts(data)
    # Get unnested time series
    ts <- .ts(data)
    # check there are no NA in distances
    .check_that(!(anyNA(ts)))
    # check samples timeline
    .check_samples_timeline(data)
}
#' @title Is the samples_validation object valid?
#' @name .check_samples_validation
#' @param samples_validation a sits tibble with validation samples
#' @param labels labels of the data cube to be validated
#' @param timeline timeline of the data cube to be validated
#' @param bands  bands of the data cube to be validated
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_validation <- function(samples_validation,
                                      labels,
                                      timeline,
                                      bands) {
    .check_set_caller(".check_samples_validation")
    # check if the validation samples are ok
    .check_samples(samples_validation)
    # check if the labels matches with train data
    .check_that(
        all(.samples_labels(samples_validation) %in% labels) &&
            all(labels %in% .samples_labels(samples_validation))
    )
    # check if the timeline matches with train data
    .check_that(
        length(.samples_timeline(samples_validation)) == length(timeline)
    )
    # check if the bands matches with train data
    .check_that(
        all(.samples_bands(samples_validation) %in% bands) &&
            all(bands %in% .samples_bands(samples_validation))
    )
}
#' @title Do the samples contain a cluster column?
#' @name .check_samples_cluster
#' @param data a sits tibble with cluster col
#' @return Called for side effects.
#' @keywords internal
#' @noRd
#  Are the samples valid?
.check_samples_cluster <- function(data) {
    .check_set_caller(".check_samples_cluster")
    .check_samples(data)
    # is the input data the result of a cluster function?
    .check_that("cluster" %in% names(data))
}
#' @title Do the samples contain a valid timeline?
#' @name .check_samples_timeline
#' @param data a sits tibble
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_timeline <- function(data) {
    .check_set_caller(".check_samples_timeline")
    ts <- .ts(data)
    n_times <- unique(unlist(tapply(
        .ts_sample_id(ts), .ts_sample_id(ts), length,
        simplify = FALSE
    ), use.names = FALSE))
    .check_that(length(n_times) == 1)
}
#' @title Is the object a valid point?
#' @name .check_point
#' @param x 2D point
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_point <- function(x) {
    .check_set_caller(".check_point")
    .check_that(.is_point(x))
}
#' @title Are the predictors valid?
#' @name .check_predictors
#' @param pred a tibble with predictors values
#' @param samples samples from where the predictors have been calculated
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_predictors <- function(pred, samples) {
    .check_set_caller(".check_predictors")
    cols <- .pred_cols # From predictors API
    .check_that(cols %in% colnames(pred))
    .check_that(nrow(pred) > 0)
    n_bands <- length(.samples_bands.sits(samples))
    n_times <- length(.samples_timeline(samples))
    if (inherits(samples, "sits_base")) {
        n_bands_base <- length(.samples_base_bands(samples))
    } else {
        n_bands_base <- 0L
    }
    .check_that(ncol(pred) == 2L + n_bands * n_times + n_bands_base)
}
#' @title Does the data contain the cols of sample data and is not empty?
#' @name .check_smoothness
#' @param smoothness a vector or numeric value
#' @param nlabels    a numeric value
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_smoothness <- function(smoothness, nlabels) {
    .check_set_caller(".check_smoothness")
    .check_that(length(smoothness) == 1L || length(smoothness) == nlabels)
}
#' @title Check samples_per_class parameter
#' @name .check_samples_per_class
#' @param samples_per_class a vector with the number of values to
#' allocate per class
#' @param labels    labels of the cube
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_samples_per_class <- function(samples_per_class, labels) {
    .check_set_caller(".check_samples_per_class")
    n_labels <- length(samples_per_class)
    .check_that(n_labels >= 1L && n_labels <= length(labels))
}
#' @title Check if data contains predicted and reference values
#' @name .check_pred_ref_match
#' @param reference  vector with reference labels
#' @param predicted  vector with predicted labels
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_pred_ref_match <- function(reference, predicted) {
    .check_set_caller(".check_pred_ref_match")
    .check_that(length(reference) == length(predicted))
}
#' @title Do the samples and tile match timelines?
#' @name .check_match_timeline
#' @param samples  samples organised as a tibble
#' @param tile  one tile of a data cube
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_match_timeline <- function(samples, tile) {
    .check_set_caller(".check_samples_tile_match_timeline")
    # do they have the same timelines?
    samples_timeline_length <- length(.samples_timeline(samples))
    tiles_timeline_length <- length(.tile_timeline(tile))
    .check_that(samples_timeline_length == tiles_timeline_length)
}
#' @title Do the samples and tile match bands?
#' @name .check_match_bands
#' @param samples  samples organised as a tibble
#' @param tile  one tile of a data cube
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_match_bands <- function(samples, tile) {
    .check_set_caller(".check_samples_tile_match_bands")
    # do they have the same bands?
    tile_bands <- .tile_bands(tile)
    bands <- .samples_bands(samples)
    .check_that(all(bands %in% tile_bands))
}
#' @title Does the input data contains valid reference labels?
#' @name  .check_labels
#' @param  data vector with labels
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_labels <- function(data) {
    .check_set_caller(".check_labels")
    .check_that(!("NoClass" %in% data))
}
#' @name  .check_labels_named
#' @param  data vector with labels
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_labels_named <- function(data) {
    .check_set_caller(".check_labels_named")
    .check_chr(data, len_min = 1L, is_named = TRUE)
}
#' @title Does the class cube contain enough labels?
#' @name  .check_labels_class_cube
#' @param  cube class cube
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_labels_class_cube <- function(cube, multicores, memsize) {
    .check_set_caller(".check_labels_class_cube")
    # Get values from cube
    classes_num <- .cube_unique_values(cube, multicores, memsize)
    # Transform in characters
    classes_num <- as.character(classes_num)
    # Get label names
    labels_num <- names(unlist(.cube_labels(cube, dissolve = FALSE)))
    # Do the labels and raster numbers match?
    .check_that(all(classes_num %in% labels_num))
}
#' @title Does the probs cube contains required labels?
#' @name  .check_labels_probs_cube
#' @param  cube class cube
#' @param  labels Labels to be used
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_labels_probs_cube <- function(cube, labels) {
    .check_set_caller(".check_labels_probs_cube")
    # check that the labels are part of the cube
    .check_that(all(labels %in% .cube_labels(cube)))
}
#' @title Check if an object is a bbox
#' @noRd
#' @return Called for side effects.
.check_bbox <- function(x) {
    .check_set_caller(".check_bbox")
    .check_that(setequal(names(x), c(.bbox_cols, "crs")))
}
#' @title Check if roi is specified correcty
#' @name .check_roi
#' @param roi           Region of interest
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_roi <- function(roi = NULL) {
    # set caller to show in errors
    .check_set_caller(".check_roi")
    if (!.has(roi)) {
        return(invisible(NULL))
    }
    # check vector is named
    .check_names(roi)
    # check that names are correct
    roi_names <- names(roi)
    names_ll <- c("lon_min", "lon_max", "lat_min", "lat_max")
    names_x <- c("xmin", "xmax", "ymin", "ymax")
    .check_that(all(names_ll %in% roi_names) ||
        all(names_x %in% roi_names))
}
#' @title Check if roi or tiles are provided
#' @name .check_roi_tiles
#' @param roi         Region of interest
#' @param tiles       Tiles to be included in cube
#' @param allow_both  Allow both roi and tiles to be informed at the same
#'                     time? Default is \code{FALSE}, in which case only
#'                     one of \code{roi} or \code{tiles} can be informed.
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_roi_tiles <- function(roi, tiles, allow_both = FALSE) {
    # set caller to show in errors
    .check_set_caller(".check_roi_tiles")
    if (allow_both) {
        # Ensures that at least one spatial filter is informed
        .check_that(
            .has(roi) || .has(tiles),
            msg = .conf("messages", ".check_roi_tiles_allow_both")
        )
    } else {
        # Ensures that only a spatial filter is informed
        .check_that(xor(is.null(roi), is.null(tiles)))
    }
}
#' @title Check if grid system is supported
#' @name .check_grid_system
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @param grid_system   Requested grid system
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_grid_system <- function(grid_system) {
    .check_chr_within(
        x = grid_system,
        within = .conf_names("grid_systems"),
        case_sensitive = TRUE,
        discriminator = "one_of",
        can_repeat = FALSE,
        msg = .conf("messages", ".check_grid_system")
    )
}

#' @title Check if bands are part of a data cube
#' @name .check_cube_bands
#' @param cube          Data cube
#' @param bands         Bands to be check
#' @param add_cloud     Include the cloud band?
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_cube_bands <- function(cube, bands, add_cloud = TRUE) {
    # set caller to show in errors
    .check_set_caller(".check_cube_bands")
    # all bands are upper case
    bands <- toupper(bands)
    cube_bands <- toupper(.cube_bands(cube = cube, add_cloud = add_cloud))
    .check_that(all(bands %in% cube_bands))
}

#' @title Check if dates are in range of a data cube timeline
#' @name .check_cube_dates_range
#' @param cube  Data cube
#' @param dates Dates to be checked
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_cube_dates_range <- function(cube, dates) {
    .check_set_caller(".check_cube_dates_range")
    cube_timeline <- .as_date(.dissolve(.cube_timeline(cube)))
    .check_date_min_max(
        x = dates,
        min = min(cube_timeline),
        max = max(cube_timeline),
        msg = .conf(c("messages", ".check_cube_dates_range"))
    )
}

#' @title Check if dates are part of a data cube
#' @name .check_cube_dates
#' @param cube  Data cube
#' @param dates Dates to be checked
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_cube_dates <- function(cube, dates) {
    .check_set_caller(".check_cube_dates")
    .check_that(
        all(dates %in% .as_date(.dissolve(.cube_timeline(cube)))),
        msg = .conf(c("messages", ".check_cube_dates"))
    )
}

#' @title Check if tiles are part of a data cube
#' @name .check_cube_tiles
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param cube          Data cube
#' @param tiles         Tile to be check
#' @param add_cloud     Include the cloud band?
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_cube_tiles <- function(cube, tiles) {
    # set caller to show in errors
    .check_set_caller(".check_cube_tiles")
    .check_that(all(tiles %in% .cube_tiles(cube)))
}
#' @title Check if  cubes have the same bbox
#' @name .check_cubes_same_bbox
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cube1     input data cube
#' @param  cube2     input data cube
#' @return Called for side effects.
.check_cubes_same_bbox <- function(cube1, cube2) {
    .check_set_caller(".check_cubes_same_bbox")
    tolerance <- .conf(
        "sources", .cube_source(cube1),
        "collections", .cube_collection(cube1),
        "ext_tolerance"
    )
    check_boxes <- slider::slide2_lgl(
        cube1, cube2,
        function(tile_first, tile_cube) {
            .bbox_equal(
                .tile_bbox(tile_first),
                .tile_bbox(tile_cube),
                tolerance = tolerance
            )
        }
    )
    .check_that(all(check_boxes))
}
#' @title Check if cubes have the same size
#' @name .check_cubes_same_size
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cube1     input data cube
#' @param  cube2     input data cube
#' @return Called for side effects..
.check_cubes_same_size <- function(cube1, cube2) {
    .check_set_caller(".check_cubes_same_size")
    .check_that(
        all(.cube_ncols(cube1) == .cube_ncols(cube2)) &&
            all(.cube_nrows(cube1) == .cube_nrows(cube2))
    )
}

#' @title Check if cubes have the same tiles
#' @name .check_cubes_same_tiles
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cube1     input data cube
#' @param  cube2     input data cube
#' @return Called for side effects.
.check_cubes_same_tiles <- function(cube1, cube2) {
    .check_set_caller(".check_cubes_same_tiles")
    .check_that(nrow(cube1) == nrow(cube2))
}
#' @title Check if cubes have the same labels
#' @name .check_cubes_same_labels
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cube1     input data cube
#' @param  cube2     input data cube
#' @return Called for side effects.
.check_cubes_same_labels <- function(cube1, cube2) {
    .check_set_caller(".check_cubes_same_labels")
    .check_that(
        all(.cube_labels(cube1) %in% .cube_labels(cube2)) &&
            all(.cube_labels(cube2) %in% .cube_labels(cube1))
    )
}
#' @title Check if cubes have the same timeline
#' @name .check_cubes_same_timeline
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cube1     input data cube
#' @param  cube2     input data cube
#' @return Called for side effects.
.check_cubes_same_timeline <- function(cube1, cube2) {
    .check_set_caller(".check_cubes_same_timeline")
    .check_that(all(.cube_timeline(cube1)[[1L]] == .cube_timeline(cube2)[[1L]]))
}
#' @title Check if two cubes have the same organization
#' @name .check_cubes_match
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cube1     input data cube
#' @param  cube2     input data cube
#' @return Called for side effects.
.check_cubes_match <- function(cube1, cube2) {
    .check_set_caller(".check_cubes_match")
    # check same size
    .check_cubes_same_tiles(cube1, cube2)
    .check_cubes_same_size(cube1, cube2)
    .check_cubes_same_bbox(cube1, cube2)
    .check_cubes_same_timeline(cube1, cube2)
    .check_cubes_same_labels(cube1, cube2)
}
#' @title Check if list of probs cubes have the same organization
#' @name .check_probs_cube_lst
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  cubes         list of input data cubes
#' @return Called for side effects
.check_probs_cube_lst <- function(cubes) {
    .check_set_caller(".check_probs_cube_lst")
    .check_that(is.list(cubes))
    .check_that(length(cubes) >= 2L)
    # is every cube a probs cube?
    purrr::map(cubes, .check_is_probs_cube)
    # check same size
    first <- cubes[[1L]]
    for (i in 2L:length(cubes)) {
        .check_cubes_match(first, cubes[[i]])
    }
}
#' @title Check if list of uncertainty cubes have the same organization
#' @name .check_uncert_cube_lst
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @keywords internal
#' @noRd
#' @param  uncert_cubes     list of input data cubes
#' @return Called for side effects
.check_uncert_cube_lst <- function(uncert_cubes) {
    .check_set_caller(".check_uncert_cube_lst")
    .check_that(length(uncert_cubes) >= 2L)
    .check_that(is.list(uncert_cubes))
    # is every cube a probs cube
    purrr::map(uncert_cubes, .check_is_uncert_cube)
    # check same size
    first <- uncert_cubes[[1L]]
    for (i in 2L:length(uncert_cubes)) {
        .check_cubes_same_size(first, uncert_cubes[[i]])
    }
}
#' @title Check if errox matrix and area are cosrrect
#' @name .check_error_matrix_area
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param  error_matrix  Error matrix for classification
#' @param  area  Area of each class
#' @return Called for side effects.
#' @keywords internal
#' @noRd
#'
.check_error_matrix_area <- function(error_matrix, area) {
    .check_set_caller(".check_error_matrix_area")
    .check_that(
        x = all(dim(error_matrix) > 1L),
        msg = .conf("messages", ".check_error_matrix_area_dim")
    )
    .check_that(
        x = length(unique(dim(error_matrix))) == 1L,
        msg = .conf("messages", ".check_error_matrix_square")
    )
    .check_that(
        x = all(colnames(error_matrix) == rownames(error_matrix)),
        msg = .conf("messages", ".check_error_matrix_names")
    )
    .check_that(
        x = unique(dim(error_matrix)) == length(area),
        msg = .conf("messages", ".check_error_matrix_area")
    )
    .check_that(
        x = all(names(area) %in% colnames(error_matrix)),
        msg = .conf("messages", ".check_error_matrix_labels")
    )
}
#' @title Checks if the required packages are installed
#' @name .check_require_packages
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @param x   the name of the required package
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_require_packages <- function(x, ...,
                                    msg = "Please install package(s)") {
    .check_set_caller(".check_require_packages")
    # some packages draw at load (torch: sample() in .onLoad)
    are_packages_installed <- .rng_protect(
        purrr::map_lgl(x, requireNamespace, quietly = TRUE)
    )
    .check_that(
        all(are_packages_installed),
        msg = paste(msg, x[!are_packages_installed])
    )
}
#' @title Checks if the tibble/data.frame is empty
#' @name .check_empty_data_frame
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @param x a data frame
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_empty_data_frame <- function(x, msg = NULL, ...) {
    .check_set_caller(".check_empty_data_frame")
    .check_content_data_frame(x)
}
#' @title Checks if the endmembers parameter is valid
#' @name .check_endmembers_parameter
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @keywords internal
#' @noRd
#' @param em  Endmembers description (data.frame)
#' @return Called for side effects.
.check_endmembers_parameter <- function(em) {
    .check_set_caller(".check_endmembers_parameter")
    .check_that(inherits(em, c("data.frame", "character")))
}
#' @title Checks if the endmembers data is in a valid parameter
#' @name .check_endmembers_tbl
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @keywords internal
#' @noRd
#' @param em   Reference spectra endmembers.
#' @param cube A sits cube
#' @return Called for side effects.
.check_endmembers_tbl <- function(em) {
    .check_set_caller(".check_endmembers_tbl")
    # Pre-condition
    .check_that(!anyNA(em))
    # Pre-condition
    .check_chr_contains(
        x = colnames(em),
        contains = c("TYPE", "CLASS"),
        discriminator = "any_of",
        msg = .conf("messsages", ".check_endmembers_parameter")
    )
    .check_endmembers_fracs(em)
}
#' @title Checks if the endmembers data is in a valid parameter
#' @name .check_endmembers_fracs
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @keywords internal
#' @noRd
#' @param em   Reference spectra endmembers.
#' @param cube A sits cube
#' @return Called for side effects.
.check_endmembers_fracs <- function(em) {
    .check_set_caller(".check_endmembers_fracs")
    # Pre-condition
    .check_that(all(length(.endmembers_fracs(em)) >= 1L))
}
#' @title Checks if the bands required by endmembers exist
#' @name .check_endmembers_bands
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @keywords internal
#' @noRd
#' @param em    Reference spectra endmembers.
#' @param bands Bands to compute endmembers.
#' @return Called for side effects.
.check_endmembers_bands <- function(em, bands) {
    .check_set_caller(".check_endmembers_bands")
    .check_that(all(.band_eo(.endmembers_bands(em)) %in% bands))
}
#' @title Checks if STAC items are correct
#' @name .check_stac_items
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @param items STAC items
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_stac_items <- function(items) {
    # set caller to show in errors
    .check_set_caller(".check_stac_items")
    .check_null_parameter(items)
    .check_that(rstac::items_length(items) > 0L)
}
#' @title Checks recovery
#' @name .check_recovery
#' @param data     existing data
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_recovery <- function() {
    if (.message_warnings()) {
        message(.conf("messages", ".check_recovery"))
    }
}
#' @title Checks discriminators
#' @name .check_discriminator
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @param discriminator     discriminator for within and contains
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_discriminator <- function(discriminator) {
    .check_set_caller(".check_discriminator")
    # allowed discriminators and its print values
    discriminators <- c(
        one_of = "be only one of",
        any_of = "be at least one of",
        all_of = "be",
        none_of = "be none of",
        exactly = "be exactly"
    )
    .check_that(length(discriminator) == 1L &&
        discriminator %in% names(discriminators))
}
#' @title Check if the provided object is a vector
#' @name .check_vector_object
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @param v_obj  a sf, sfc or sfg object
#' @return No return value, called for side effects.
#' @keywords internal
#' @noRd
.check_vector_object <- function(v_obj) {
    .check_set_caller(".check_vector_object")
    .check_chr_contains(
        x = class(v_obj),
        contains = c("sf", "sfc", "sfg"),
        discriminator = "one_of",
        msg = .conf("messages", ".check_vector_object")
    )
}
#' @title Checks local items
#' @name .check_local_items
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @param items      Items with information on local cube
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_local_items <- function(items) {
    .check_set_caller(".check_local_items")
    # pre-condition
    .check_tiles(unique(items[["tile"]]))
}
#' @title Checks tiles
#' @name .check_tiles
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param tiles     vector with tile names
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_tiles <- function(tiles) {
    .check_set_caller(".check_tiles")
    # pre-condition
    .check_that(.has(tiles))
}
#' @title Checks palette
#' @name .check_palette
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param palette      Character vector with palette name
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_palette <- function(palette) {
    # verifies if cols4all package is installed
    .check_require_packages("cols4all")
    # set caller to show in errors
    .check_set_caller(".check_palette")
    # check if palette name is in RColorBrewer
    brewer_pals <- rownames(RColorBrewer::brewer.pal.info)
    # if not a Brewer palette, check that it is a cols4all palette
    if (!palette %in% brewer_pals) {
        .check_chr_contains(
            x = cols4all::c4a_palettes(),
            contains = palette,
            discriminator = "any_of"
        )
    }
}
#' @title Check legend defined as tibble
#' @name .check_legend
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param legend      Legend (as tibble)
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_legend <- function(legend) {
    .check_set_caller(".check_legend")
    .check_chr_contains(
        x = colnames(legend),
        contains = c("name", "color"),
        discriminator = "all_of",
        msg = .conf("messages", ".check_legend")
    )
}
#' @title Checks legend_position
#' @name .check_legend_position
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param legend_position      Character vector with legend position
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_legend_position <- function(legend_position) {
    .check_set_caller(".check_legend_position")
    .check_chr_contains(
        x = legend_position,
        contains = c("outside", "inside"),
        discriminator = "one_of",
        msg = .conf("messages", ".check_legend_position")
    )
}
#' @title Checks if band is in list of bands
#' @name .check_band_in_bands
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param band    Name of band
#' @param bands   List of bands
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_band_in_bands <- function(band, bands) {
    .check_set_caller(".check_band_in_bands")
    .check_chr_contains(
        x = bands,
        contains = band,
        discriminator = "one_of",
        msg = .conf("messages", ".check_band_in_bands")
    )
}
#' @title Checks shapefile attribute
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @name .check_shp_attribute
#' @param sf_shape      sf object read from a shapefile
#' @param shp_attr      name of attribute param in shapefile
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_shp_attribute <- function(sf_shape, shp_attr) {
    # set caller to show in errors
    .check_set_caller(".check_shp_attribute")
    # get the data frame associated to the shapefile
    shp_df <- sf::st_drop_geometry(sf_shape)
    if (.has(shp_attr)) {
        .check_that(length(as.character(shp_df[1L, (shp_attr)])) > 0L)
    }
}
#' @title Checks validation file
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @name .check_validation_file
#' @param validation     Path to a CSV file
#' @param shp_attr      name of attribute param in shapefile
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_validation_file <- function(validation) {
    # set caller to show in errors
    .check_set_caller(".check_validation_file")
    if (is.character(validation)) {
        .check_that(tolower(.file_ext(validation)) == "csv")
    }
}
#' @title Checks distance method
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @description
#' Checks if the parameter is a valid distance method for a dendrogram
#' @param dist_method    Distance method
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_dist_method <- function(dist_method) {
    .check_set_caller(".check_dist_method")
    .check_that(dist_method %in% .conf("dendro_dist_method"))
}
#' @title Checks linkage method
#' @name .check_linkage_method
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @description
#' Checks if the parameter is a valid linkage method for a dendrogram
#' @param linkage    Linkage method
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_linkage_method <- function(linkage) {
    .check_set_caller(".check_linkage_method")
    .check_that(linkage %in% .conf("dendro_linkage"))
}
#' @title Check netrc file
#' @name .check_netrc_gdal
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @description
#' Check if netrc file exists and if its content is correct
#' @param attributes    Attributes required from the netrc file
#' @return Called for side effects
#' @keywords internal
#' @noRd
.check_netrc_gdal <- function(attributes) {
    .check_set_caller(".check_netrc_gdal")
    # define if the current GDAL version is reading netrc from env variable
    is_gdal_reading_netrc <- .gdal_version() >= numeric_version("3.7.0")
    # define from where `netrc` file must be loaded
    # case 1 - gdal environment variable (requires GDAL >= 3.7.0)
    netrc_from_var <- ifelse(
        is_gdal_reading_netrc,
        Sys.getenv("GDAL_HTTP_NETRC_FILE", unset = NA),
        NA
    )
    # case 2 - netrc file stored in user home directory
    netrc_from_home <- ifelse(
        .Platform[["OS.type"]] == "windows",
        .conf("gdal_netrc_file_path_win"),
        .conf("gdal_netrc_file_path")
    )
    # define which netrc file will be used
    netrc_file <- ifelse(
        is.na(netrc_from_var),
        netrc_from_home,
        netrc_from_var
    )
    # if the env variable is used, then, warning users not to set the GDAL
    # variable using `Sys.setenv`
    if (!is.na(netrc_from_var)) {
        warning(.conf("messages", ".check_netrc_gdal_var"))
    }
    # check if file exist
    .check_that(file.exists(netrc_file))
    # load netrc content
    netrc_content <- readLines(netrc_file)
    # check netrc file content
    .check_that(
        any(
            purrr::map_lgl(netrc_content, function(x) {
                stringr::str_detect(x, attributes)
            })
        )
    )
}
#' @title Check torch hyperparameters
#' @name .check_opt_hparams
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param opt_hparams            Hyperparameters.
#' @param optim_params_function  Function used for optimization.
#' @return Called for side effects
#' @keywords internal
#' @noRd
#
.check_opt_hparams <- function(opt_hparams, optim_params_function) {
    .check_lst_parameter(opt_hparams,
        msg = .conf("messages", ".check_opt_hparams")
    )
    .check_chr_within(
        x = names(opt_hparams),
        within = names(optim_params_function),
        msg = .conf("messages", ".check_opt_hparams")
    )
}
#' @title Check that cube period is unique
#' @name .check_unique_period
#' @param cube              Data cube.
#' @return Called for side effects
#' @keywords internal
#' @noRd
#
.check_unique_period <- function(cube) {
    .check_that(
        x = length(.cube_period(cube)) == 1L,
        msg = .conf("messages", ".check_unique_period")
    )
}
#' @name .check_source
#' @noRd
#' @description Is a source available in sits?
#' @return  Called for side effects
#'
.check_source <- function(source) {
    .check_set_caller(".check_source")
    # source is upper case
    source <- toupper(source)
    # check source
    .check_chr(source, len_min = 1L, len_max = 1L)
    .check_chr_within(source, within = .sources())
}
#' @name .check_source_collection
#' @noRd
#' @description \code{.check_source_collection()} checks if a collection
#' is from a source.
#' @return Called for side effects
.check_source_collection <- function(source,
                                     collection) {
    # set calller for error msg
    .check_set_caller(".check_source_collection")
    # check collection
    .check_chr_parameter(collection, len_min = 1L, len_max = 1L)
    .check_chr_within(collection,
        within = .source_collections(source = source)
    )
}
#' @title Check band availability
#' @name .check_bands_collection
#' @description Checks if the requested bands are available in the collection
#'
#' @keywords internal
#' @noRd
#' @param source        Data source
#' @param collection    Collection to be searched in the data source.
#' @param bands         Bands to be included.
#'
#' @return              Called for side effects.
.check_bands_collection <- function(source, collection, bands) {
    # set caller to show in errors
    .check_set_caller(".check_bands_collection")

    sits_bands <- .source_bands(
        source = source,
        collection = collection
    )
    source_bands <- .source_bands_band_name(
        source = source,
        collection = collection
    )
    .check_chr_within(
        x = bands,
        within = c(sits_bands, source_bands)
    )
}
#' @name .check_tiles_source_collection
#' @noRd
#' @description  checks if a collection
#' requires tiles to be defined
#' @return Called for side effects
#'
.check_tiles_source_collection <- function(source, collection, tiles) {
    .check_set_caller(".check_tiles_source_collection")
    res <- .try(
        .conf(
            "sources", source,
            "collections", collection,
            "tile_required"
        ),
        .default = "false"
    )
    if (res) {
        # Are the tiles provided?
        .check_chr_parameter(
            x = tiles,
            allow_empty = FALSE,
            len_min = 1L
        )
    }
}
#' @title Check that the requested bands exist in the samples
#' @name .check_samples_bands
#' @keywords internal
#' @noRd
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples       Time series with the samples
#' @param bands         Requested bands of the data sample
#' @return              Called for side effects.
#'
.check_samples_bands <- function(samples, bands) {
    # set caller to show in errors
    .check_set_caller(".check_samples_bands")
    .check_chr_within(
        x = bands,
        within = .samples_bands(samples)
    )
}

#' @title Check that the provided dates are in samples
#' @name .check_samples_dates
#' @keywords internal
#' @noRd
#'
#' @param samples       Time series with the samples
#' @param dates         Character vector with dates
#'
#' @return              Called for side effects.
.check_samples_dates_range <- function(samples, dates) {
    # set caller to show in errors
    .check_set_caller(".check_samples_dates_range")

    .check_date_min_max(
        x = dates,
        min = .ts_min_date(.ts(samples)),
        max = .ts_max_date(.ts(samples)),
        msg = .conf(c("messages", ".check_samples_dates_range"))
    )
}

#' @title Check that the provided dates are in samples timeline
#' @name .check_samples_dates
#' @keywords internal
#' @noRd
#'
#' @param samples       Time series with the samples
#' @param dates         Character vector with dates
#'
#' @return              Called for side effects.
.check_samples_dates <- function(samples, dates) {
    # set caller to show in errors
    .check_set_caller(".check_samples_dates")

    .check_that(
        all(dates %in% unique(.ts_index(.ts(samples)))),
        msg = .conf(c("messages", ".check_samples_dates"))
    )
}

#' @title Check for block object consistency
#' @name .check_raster_block
#' @keywords internal
#' @noRd
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @return  No value, called for side effects.
.check_raster_block <- function(block) {
    # set caller to show in errors
    .check_set_caller(".check_raster_block")
    # precondition 1
    .check_chr_contains(
        x = names(block),
        contains = c("row", "nrows", "col", "ncols")
    )
    # precondition 2
    .check_that(block[["row"]] > 0L && block[["col"]] > 0L)
    # precondition 3
    .check_that(block[["nrows"]] > 0L && block[["ncols"]] > 0L)
}
#' @title Check for bbox object consistency
#' @name .check_raster_bbox
#' @keywords internal
#' @noRd
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @param bbox   Bounding box of raster data cube
#' @return  No value, called for side effects.
.check_raster_bbox <- function(bbox) {
    # set caller to show in errors
    .check_set_caller(".check_raster_bbox")
    # precondition 1
    .check_chr_contains(
        x = names(bbox),
        contains = c("xmin", "xmax", "ymin", "ymax")
    )
    # precondition 2
    .check_that(bbox[["ymin"]] < bbox[["ymax"]])
    # precondition 3
    .check_that(bbox[["xmin"]] < bbox[["xmax"]])
}
#' @title Check for bbox tolerance
#' @name .check_raster_bbox_tolerance
#' @keywords internal
#' @noRd
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @param bbox        Bounding box of raster data cube
#' @param tile        Tile to be matched against
#' @param tolerance   Tolerance for edge cases
#' @return  No value, called for side effects.
.check_raster_bbox_tolerance <- function(bbox, tile, tolerance = 0.001) {
    # set caller to show in errors
    .check_set_caller(".check_raster_bbox_tolerance")
    # pre-conditions
    .check_that(
        bbox[["xmin"]] < bbox[["xmax"]] &&
            bbox[["ymin"]] < bbox[["ymax"]] + tolerance &&
            bbox[["xmin"]] >= tile[["xmin"]] - tolerance &&
            bbox[["xmax"]] <= tile[["xmax"]] + tolerance &&
            bbox[["ymin"]] >= tile[["ymin"]] - tolerance &&
            bbox[["ymax"]] <= tile[["ymax"]] + tolerance
    )
}
#' @title Check for bbox tolerance
#' @name .check_model_has_stats
#' @keywords internal
#' @noRd
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @param ml_model    ML/DL model.
#' @return  No value, called for side effects.
.check_model_has_stats <- function(ml_model) {
    # set caller to show in errors
    .check_set_caller(".check_model_has_stats")
    # pre-conditions
    .check_that(
        .has_not(
            environment(ml_model)[["stats"]]
        )
    )
}
#' @title Check if model supports bands
#' @name .check_model_has_bands
#' @keywords internal
#' @noRd
#' @param ml_model    ML/DL model.
#' @param bands      Character vector with band names
#' @return  No value, called for side effects.
.check_model_has_bands <- function(ml_model, bands) {
    # set caller to show in errors
    .check_set_caller(".check_model_has_bands")
    # pre-conditions
    .check_that(all(.ml_bands(ml_model) %in% bands),
        msg = .conf("messages", ".check_model_has_bands")
    )
}
#' @title Check that the training set fills one batch
#' @name .check_train_batch
#' @keywords internal
#' @noRd
#' @param n_train     Number of items of the training set.
#' @param batch_size  Batch size of the training.
#' @return  No value, called for side effects.
.check_train_batch <- function(n_train, batch_size) {
    .check_set_caller(".check_train_batch")
    # luz drops an incomplete last batch, so a smaller set trains nothing
    .check_that(n_train >= batch_size)
}
#' @title Check torch model version for compatibility
#' @name .check_torch_model_version
#' @keywords internal
#' @noRd
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Souza, \email{lipecaso@@gmail.com}
#' @param ml_model    ML/DL model.
#' @return  No value, called for side effects.
.check_torch_model_version <- function(ml_model) {
    # pre-conditions
    .check_that(
        !".torch_as_dataset" %in% all.names(body(ml_model)),
        msg = .conf("messages", ".check_torch_model_version")
    )
}
#' @title Check if grid system is supported
#' @name .check_snic_grid
#' @author Rolf Simoes, \email{rolf.simoes@@gmail.com}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @param snic_grid   Requested SNIC grid system
#' @return Called for side effects.
#' @keywords internal
#' @noRd
.check_snic_grid <- function(snic_grid) {
    .check_chr_contains(
        x = .conf("snic_grids"),
        contains = snic_grid,
        case_sensitive = TRUE,
        discriminator = "one_of",
        can_repeat = FALSE,
        msg = .conf("messages", ".check_snic_grid")
    )
}
#' @title Preconditions for multi-layer perceptron
#' @name .ckeck_pre_sits_mlp
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples            Time series with the training samples.
#' @param epochs             Number of iterations to train the model.
#' @param batch_size         Number of samples per gradient update.
#' @param layers             Vector with number of hidden nodes in each layer.
#' @param dropout_rates      Vector with the dropout rates (0,1)
#'                           for each layer.
#' @param patience           Number of epochs without improvements until
#'                           training stops.
#' @param min_delta	         Minimum improvement in loss function
#'                           to reset the patience counter.
#' @param verbose            Verbosity mode (TRUE/FALSE). Default is FALSE.
#' @keywords internal
#' @noRd
#' @return                   Called for side effects.
#'
.check_pre_sits_mlp <- function(samples, epochs, batch_size,
                                layers, dropout_rates,
                                patience, min_delta, embedding_dim,
                                verbose) {
    # Pre-conditions:
    if (.has(embedding_dim)) {
        .check_samples_pre_train(samples)
    } else {
        .check_samples_train(samples)
    }
    .check_int_parameter(epochs)
    .check_int_parameter(batch_size)
    .check_int_parameter(layers)
    .check_num_parameter(dropout_rates,
        min = 0.0, max = 1.0,
        len_min = length(layers), len_max = length(layers)
    )
    .check_that(length(layers) == length(dropout_rates),
        msg = .conf("messages", "sits_mlp_layers_dropout")
    )
    .check_int_parameter(patience)
    .check_num_parameter(min_delta, min = 0.0)
    .check_lgl_parameter(verbose)
}
#' @title Preconditions for temporal convolutional neural network models
#' @name .check_pre_sits_tempcnn
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples            Time series with the training samples.
#' @param cnn_layers         Number of 1D convolutional filters per layer
#' @param cnn_kernels        Size of the 1D convolutional kernels.
#' @param cnn_dropout_rates  Dropout rates for 1D convolutional filters.
#' @param dense_layer_nodes  Number of nodes in the dense layer.
#' @param dense_layer_dropout_rate  Dropout rate (0,1) for the dense layer.
#' @param epochs             Number of iterations to train the model.
#' @param batch_size         Number of samples per gradient update.
#' @param lr_decay_epochs    Number of epochs to reduce learning rate.
#' @param lr_decay_rate      Decay factor for reducing learning rate.
#' @param patience           Number of epochs without improvements until
#'                           training stops.
#' @param min_delta	         Minimum improvement in loss function
#'                           to reset the patience counter.
#' @param verbose            Verbosity mode (TRUE/FALSE). Default is FALSE.
#'
#' @keywords internal
#' @noRd
#'
#' @return                   Called for side effects.
#'
.check_pre_sits_tempcnn <- function(samples, cnn_layers, cnn_kernels,
                                    cnn_dropout_rates, dense_layer_nodes,
                                    dense_layer_dropout_rate, epochs, batch_size,
                                    lr_decay_epochs, lr_decay_rate,
                                    patience, min_delta, embedding_dim,
                                    verbose) {
    # Pre-conditions:
    if (.has(embedding_dim)) {
        .check_samples_pre_train(samples)
    } else {
        .check_samples_train(samples)
    }
    .check_int_parameter(cnn_layers, len_max = 2L^31L - 1L)
    .check_int_parameter(cnn_kernels,
        len_min = length(cnn_layers),
        len_max = length(cnn_layers)
    )

    .check_num_parameter(cnn_dropout_rates,
        min = 0.0, max = 1.0,
        len_min = length(cnn_layers),
        len_max = length(cnn_layers)
    )
    .check_int_parameter(dense_layer_nodes, len_max = 1L)
    .check_num_parameter(dense_layer_dropout_rate,
        min = 0.0, max = 1.0, len_max = 1L
    )
    .check_int_parameter(epochs)
    .check_int_parameter(batch_size)
    .check_int_parameter(lr_decay_epochs)
    .check_num_parameter(lr_decay_rate, exclusive_min = 0.0, max = 1.0)
    .check_int_parameter(patience)
    .check_num_parameter(min_delta, min = 0.0)
    .check_lgl_parameter(verbose)
}
#' @title Preconditions for ResNet models
#' @name .check_pre_sits_resnet
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples            Time series with the training samples.
#' @param blocks             Number of 1D convolutional filters for
#'                           each block of three layers.
#' @param kernels            Size of the 1D convolutional kernels
#' @param epochs             Number of iterations to train the model.
#'                           for each layer of each block.
#' @param batch_size         Number of samples per gradient update.
#' @param validation_split   Fraction of training data
#'                           to be used as validation data.
#' @param lr_decay_epochs    Number of epochs to reduce learning rate.
#' @param lr_decay_rate      Decay factor for reducing learning rate.
#' @param patience           Number of epochs without improvements until
#'                           training stops.
#' @param min_delta	         Minimum improvement in loss function
#'                           to reset the patience counter.
#' @param verbose            Verbosity mode (TRUE/FALSE). Default is FALSE.
#'
#' @keywords internal
#' @noRd
#'
#' @return                   Called for side effects.
#'
.check_pre_sits_resnet <- function(samples, blocks, kernels,
                                   epochs, batch_size,
                                   lr_decay_epochs, lr_decay_rate,
                                   patience, min_delta, embedding_dim,
                                   verbose) {
    # Pre-conditions:
    if (.has(embedding_dim)) {
        .check_samples_pre_train(samples)
    } else {
        .check_samples_train(samples)
    }
    .check_int_parameter(blocks, len_max = 2L^31L - 1L)
    .check_int_parameter(kernels,
        len_min = length(blocks),
        len_max = length(blocks)
    )
    .check_int_parameter(epochs)
    .check_int_parameter(batch_size)
    .check_int_parameter(lr_decay_epochs)
    .check_num_parameter(lr_decay_rate, exclusive_min = 0.0, max = 1.0)
    .check_int_parameter(patience)
    .check_num_parameter(min_delta, min = 0.0)
    .check_lgl_parameter(verbose)
}
#' @title Preconditions for Lightweight Temporal Self-Attention Encoder
#'        and Temporal Self-Attention Encoder.
#' @name .check_pre_sits_lighttae
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples            Time series with the training samples
#'                           (tibble of class "sits").
#' @param epochs             Number of iterations to train the model
#'                           (integer, min = 1, max = 20000).
#' @param batch_size         Number of samples per gradient update
#'                           (integer, min = 16L, max = 2048L)
#' @param lr_decay_epochs    Number of epochs to reduce learning rate.
#' @param lr_decay_rate      Decay factor for reducing learning rate.
#' @param patience           Number of epochs without improvements until
#'                           training stops.
#' @param min_delta	         Minimum improvement in loss function
#'                           to reset the patience counter.
#' @param verbose            Verbosity mode (TRUE/FALSE). Default is FALSE.
#'
#' @keywords internal
#' @noRd
#' @return Called for side effects.
#'
.check_pre_sits_lighttae <- function(samples, epochs, batch_size,
                                     lr_decay_epochs, lr_decay_rate,
                                     patience, min_delta,
                                     embedding_dim, verbose) {
    # Pre-conditions:
    if (.has(embedding_dim)) {
        .check_samples_pre_train(samples)
    } else {
        .check_samples_train(samples)
    }
    .check_int_parameter(epochs, min = 1L, max = 20000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_int_parameter(lr_decay_epochs, min = 1L)
    .check_num_parameter(lr_decay_rate, exclusive_min = 0.0, max = 1.0)
    .check_int_parameter(patience, min = 1L)
    .check_num_parameter(min_delta, min = 0.0)
    .check_lgl_parameter(verbose)
}

#' @title Preconditions for masked autoencoder
#' @name .ckeck_pre_sits_mae
#'
#' @author Alexandre Assuncao, \email{alexcarssuncao@@gmail.com}
#'
#' @param samples            Time series with the training samples.
#' @param epochs             Number of iterations to train the model.
#' @param batch_size         Number of samples per gradient update.
#' @param encoder            Character. Which encoder backbone to use.
#' @param decoder_width      Number of neurons in decoder MLP middle layer.
#' @param masking_method     Character. How to select masked positions.
#' @param mask_ratio         Numeric in (0,1). Fraction of time-steps to mask.
#' @param bands_prefix       Character. Prefix of each embedding dimension.
#' @param verbose            Verbosity mode (TRUE/FALSE). Default is FALSE.
#' @keywords internal
#' @noRd
#' @return                   Called for side effects.
#'
.check_pre_sits_mae <- function(samples,
                                epochs,
                                batch_size,
                                encoder,
                                decoder_width,
                                masking_method,
                                mask_ratio,
                                masked_bands,
                                bands_prefix,
                                verbose) {
    # Pre-conditions:
    .check_samples_pre_train(samples)
    .check_int_parameter(epochs, min = 1L, max = 1000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_that(is.function(encoder))
    .check_int_parameter(decoder_width, min = 1L)
    .check_chr_within(
        x = masking_method,
        within = c("random", "contiguous"),
        msg = .conf("messages", "sits_mae_invalid_masking_method")
    )
    .check_chr(masked_bands,
        allow_empty = FALSE,
        len_min = 1L,
        allow_null = TRUE
    )
    if (!is.null(masked_bands)) {
        .check_length(intersect(masked_bands, .samples_bands(samples)),
            len_min = 1L,
            msg = .conf("messages", "sits_mae_invalid_masked_bands")
        )
    }
    .check_num_parameter(mask_ratio, min = 0.0, max = 1.0)
    .check_chr_parameter(
        x = bands_prefix,
        allow_empty = FALSE,
        len_min = 1L
    )
    .check_lgl_parameter(verbose)
}
#' @title Preconditions for Barlow Twins contrastive pre-training
#' @name .check_pre_sits_barlow_twins
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples          Time series with the training samples.
#' @param epochs           Number of training iterations.
#' @param batch_size       Number of samples per gradient update.
#' @param encoder_model    Encoder backbone factory function.
#' @param bands_prefix     Character prefix for embedding dimension names.
#' @param verbose          Verbosity flag (logical).
#' @keywords internal
#' @noRd
#' @return Called for side effects.
.check_pre_sits_barlow_twins <- function(samples,
                                         epochs,
                                         batch_size,
                                         encoder_model,
                                         bands_prefix,
                                         verbose) {
    .check_samples_pre_train(samples)
    .check_int_parameter(epochs, min = 1L, max = 1000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_that(is.function(encoder_model))
    .check_chr_parameter(
        x           = bands_prefix,
        allow_empty = FALSE,
        len_min     = 1L
    )
    .check_lgl_parameter(verbose)
}

#' @title Pre-conditions for \code{sits_contrastive_learning}
#' @name .check_pre_sits_contrastive_learning
#'
#' @author Alexandre Assuncao, \email{alexcarssuncao@@gmail.com}
#'
#' @param samples         Time series with the training samples.
#' @param epochs          Number of training iterations.
#' @param batch_size      Number of samples per gradient update.
#' @param encoder_model   Encoder backbone factory function.
#' @param bands_prefix    Character prefix for embedding dimension names.
#' @param verbose         Verbosity flag (logical).
#' @keywords internal
#' @noRd
#' @return Called for side effects.
.check_pre_sits_contrastive_learning <- function(samples,
                                                 epochs,
                                                 batch_size,
                                                 encoder_model,
                                                 bands_prefix,
                                                 verbose) {
    .check_samples_pre_train(samples)
    .check_int_parameter(epochs, min = 1L, max = 1000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_that(is.function(encoder_model))
    .check_chr_parameter(
        x           = bands_prefix,
        allow_empty = FALSE,
        len_min     = 1L
    )
    .check_lgl_parameter(verbose)
}

#' @title Pre-conditions for \code{sits_ssl_barlow_twins}
#' @name .check_pre_sits_ssl_barlow_twins
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples       Time series with the training samples.
#' @param epochs        Number of training iterations.
#' @param batch_size    Number of samples per gradient update.
#' @param encoder_model Encoder backbone factory function.
#' @param bt_lambda     Weight of the redundancy-reduction (off-diagonal) term.
#' @param bands_prefix  Character prefix for embedding dimension names.
#' @param verbose       Verbosity flag (logical).
#' @keywords internal
#' @noRd
#' @return Called for side effects.
.check_pre_sits_ssl_barlow_twins <- function(samples,
                                             epochs,
                                             batch_size,
                                             encoder_model,
                                             bt_lambda,
                                             bands_prefix,
                                             verbose) {
    .check_samples_pre_train(samples)
    .check_int_parameter(epochs, min = 1L, max = 1000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_that(is.function(encoder_model))
    .check_num_parameter(bt_lambda, min = 0)
    .check_chr_parameter(
        x           = bands_prefix,
        allow_empty = FALSE,
        len_min     = 1L
    )
    .check_lgl_parameter(verbose)
}

#' @title Pre-condition checks for \code{sits_ssl_lejepa()}
#' @name .check_pre_sits_ssl_lejepa
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples       Time series with the training samples.
#' @param epochs        Number of training iterations.
#' @param batch_size    Number of samples per gradient update.
#' @param encoder_model Encoder backbone factory function.
#' @param lambda        Trade-off between invariance and SIGReg.
#' @param num_knots     Number of quadrature knots for SIGReg.
#' @param num_slices    Number of random projection directions for SIGReg.
#' @param bands_prefix  Character prefix for embedding dimension names.
#' @param verbose       Verbosity flag (logical).
#' @keywords internal
#' @noRd
#' @return Called for side effects.
.check_pre_sits_ssl_lejepa <- function(samples,
                                       epochs,
                                       batch_size,
                                       encoder_model,
                                       lambda,
                                       num_knots,
                                       num_slices,
                                       bands_prefix,
                                       verbose) {
    .check_samples_pre_train(samples)
    .check_int_parameter(epochs, min = 1L, max = 1000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_that(is.function(encoder_model))
    .check_num_parameter(lambda, exclusive_min = 0, max = 1)
    .check_int_parameter(num_knots, min = 3L, max = 100L)
    .check_int_parameter(num_slices, min = 16L, max = 2048L)
    .check_chr_parameter(
        x           = bands_prefix,
        allow_empty = FALSE,
        len_min     = 1L
    )
    .check_lgl_parameter(verbose)
}

#' @title Pre-condition checks for \code{sits_ssl_vicreg()}
#' @name .check_pre_sits_ssl_vicreg
#'
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @param samples       Time series with the training samples.
#' @param epochs        Number of training iterations.
#' @param batch_size    Number of samples per gradient update.
#' @param encoder_model Encoder backbone factory function.
#' @param sim_coeff     Weight of the invariance (MSE) term.
#' @param std_coeff     Weight of the variance (hinge) term.
#' @param cov_coeff     Weight of the covariance (off-diagonal) term.
#' @param bands_prefix  Character prefix for embedding dimension names.
#' @param verbose       Verbosity flag (logical).
#' @keywords internal
#' @noRd
#' @return Called for side effects.
.check_pre_sits_ssl_vicreg <- function(samples,
                                       epochs,
                                       batch_size,
                                       encoder_model,
                                       sim_coeff,
                                       std_coeff,
                                       cov_coeff,
                                       bands_prefix,
                                       verbose) {
    .check_samples_pre_train(samples)
    .check_int_parameter(epochs, min = 1L, max = 1000L)
    .check_int_parameter(batch_size, min = 16L, max = 2048L)
    .check_that(is.function(encoder_model))
    .check_num_parameter(sim_coeff, min = 0)
    .check_num_parameter(std_coeff, min = 0)
    .check_num_parameter(cov_coeff, min = 0)
    .check_chr_parameter(
        x           = bands_prefix,
        allow_empty = FALSE,
        len_min     = 1L
    )
    .check_lgl_parameter(verbose)
}

#' @title Check parameters of the constrained Neyman allocation
#' @name .check_neyman_allocation
#' @keywords internal
#' @noRd
#' @param prop         Proportion of area of each class (named vector).
#' @param std_dev      Standard deviation of each stratum.
#' @param sample_size  Total number of samples to be allocated.
#' @param min_samples  Minimum samples per class (scalar or named vector).
#' @param max_samples  Maximum samples per class (scalar or named vector).
#' @return Called for side effects.
.check_neyman_allocation <- function(prop,
                                     std_dev,
                                     sample_size,
                                     min_samples,
                                     max_samples) {
    labels <- names(prop)
    # class-specific constraints must be named after the classes
    .check_neyman_quota_names <- function(x, key) {
        .check_that(
            length(x) == 1L ||
                (.has(names(x)) &&
                    !anyDuplicated(names(x)) &&
                    setequal(names(x), labels)),
            msg = .conf("messages", key)
        )
    }
    .check_neyman_quota_names(
        min_samples, "sits_sampling_design_min_samples_names"
    )
    .check_neyman_quota_names(
        max_samples, "sits_sampling_design_max_samples_names"
    )
    # expand scalar constraints and align named ones with the labels
    expand <- function(x) {
        if (length(x) == 1L) rep_len(x, length(labels)) else unname(x[labels])
    }
    min_vals <- expand(min_samples)
    max_vals <- expand(max_samples)
    .check_that(
        all(is.finite(prop)) && all(prop > 0) &&
            all(is.finite(std_dev)) && all(std_dev >= 0),
        msg = .conf("messages", "sits_sampling_design_prop_sd")
    )
    .check_that(
        length(sample_size) == 1L && is.finite(sample_size) &&
            sample_size == floor(sample_size) && sample_size >= 1L,
        msg = .conf("messages", "sits_sampling_design_sample_size")
    )
    .check_that(
        all(is.finite(min_vals)) && all(min_vals >= 1L) &&
            all(min_vals == floor(min_vals)) &&
            !anyNA(max_vals) && all(max_vals >= min_vals) &&
            all(max_vals == floor(max_vals)),
        msg = .conf("messages", "sits_sampling_design_quotas")
    )
    .check_that(
        sum(min_vals) <= sample_size,
        msg = .conf("messages", "sits_sampling_design_min_budget")
    )
    .check_that(
        sum(max_vals) >= sample_size,
        msg = .conf("messages", "sits_sampling_design_max_budget")
    )
}
