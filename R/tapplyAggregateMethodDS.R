#' @title tapplyAggregateMethodDS
#' @description
#' Generic grouped aggregate on the server using whitelisted aggregate functions.
#' This function applies one or more aggregate functions to a vector \code{X}
#' grouped by one or more factor variables, analogous to \code{base::tapply},
#' but executed entirely server-side within the DataSHIELD framework.
#' If \code{INDEX.names.transmit} is \code{NULL} or empty, the functions are
#' applied to the whole vector without grouping.
#'
#' Disclosure control: execution is refused when any group contains fewer
#' observations than \code{nfilter.tab}.
#'
#' @param X.name character scalar. Name of the vector to summarise, given as a
#'   string that is evaluated server-side (e.g. \code{"D$BMI"}).
#' @param INDEX.names.transmit character scalar. Comma-separated names of the
#'   factor variables used for grouping, evaluated server-side
#'   (e.g. \code{"D$SEX,D$CENTER"}). Pass \code{NULL} or an empty string to
#'   apply the aggregate functions to the whole vector without grouping.
#' @param FUN.name.transmit character scalar. Comma-separated names of the
#'   aggregate functions to apply (e.g. \code{"meanDS,varDS"}). Each name must
#'   match exactly one entry in the server whitelist
#'   (\code{applyDS.allowed.functions} or \code{default.applyDS.allowed.functions});
#'   both short names (\code{meanDS}) and fully qualified names
#'   (\code{dsBase::meanDS}) are accepted.
#' @param FUN.pars.transmit arguments forwarded to the aggregate functions.
#'   Two formats are accepted:
#'   \itemize{
#'     \item \strong{List} (server-internal calls): a named list whose names
#'       match \code{FUN.name.transmit}.  For a single function an unnamed flat
#'       list of arguments is also accepted.
#'     \item \strong{Base64-encoded JSON string} (DataSHIELD client calls): the
#'       string is decoded to JSON and then to an R list.  Padding characters
#'       (\code{=}) are restored automatically before decoding.
#'   }
#'   For \emph{multiple} functions the top-level list must be named, with one
#'   element per function name, each element itself a (possibly empty) list of
#'   arguments: \code{list(meanDS = list(), varDS = list(na.rm = TRUE))}.
#'   Defaults to \code{list()} (no extra arguments).
#' @param simplify logical. Passed to \code{base::tapply}. If \code{FALSE}
#'   (default), the result of each function is always returned as a list or
#'   array without further simplification.
#' @param array2DF logical. If \code{TRUE}, converts the \code{tapply} result
#'   to a \code{data.frame} via \code{array2DF()} (grouped) or
#'   \code{as.data.frame()} (ungrouped). Default \code{FALSE}.
#' @param wrapErrors logical. If \code{TRUE} (default), each aggregate function
#'   call is wrapped in \code{tryCatch}. On error, instead of stopping, the
#'   branch returns a list with elements \code{ValidityMessage},
#'   \code{ok = FALSE}, \code{error} (the message), and \code{class} (the
#'   condition class). If \code{FALSE}, errors propagate normally.
#'
#' @return A named list with one element per requested aggregate function.
#'   The element name is the function name with its first letter uppercased
#'   (e.g. \code{"meanDS"} → \code{"MeanDS"}).
#'   \itemize{
#'     \item \strong{Grouped} (\code{INDEX.names.transmit} given): an array
#'       (or \code{data.frame} if \code{array2DF = TRUE}) with dimension names
#'       prefixed by the factor name (e.g. \code{"D$SEX.male"}).
#'     \item \strong{Ungrouped} (\code{INDEX.names.transmit = NULL}): an array
#'       (or \code{data.frame} if \code{array2DF = TRUE}) containing the
#'       scalar result.
#'     \item \strong{Error branch} (only when \code{wrapErrors = TRUE}): a list
#'       with \code{$ValidityMessage}, \code{$ok = FALSE}, \code{$error}, and
#'       \code{$class} instead of a numeric result.
#'   }
#'
#' @examples
#' \dontrun{
#' # server-side example (illustrative)
#' D$BMI <- rnorm(200)
#' D$SEX <- factor(rep(c("male", "female"), each = 100))
#' D$COUNTRY <- factor(rep(c("DE", "FR"), times = 100))
#'
#' tapplyAggregateMethodDS(
#'   X.name              = "D$BMI",
#'   INDEX.names.transmit = "D$SEX,D$COUNTRY",
#'   FUN.name.transmit   = "meanDS,varDS" # not:  c("meanDS", "varDS") ?
#' )
#' }
#' @export
tapplyAggregateMethodDS <- function(X.name, INDEX.names.transmit, FUN.name.transmit, FUN.pars.transmit = list(), simplify=FALSE, array2DF=FALSE, wrapErrors=TRUE, complete.cases = FALSE) {

  # Check Privacy Control Level.
  dsBase::checkPermissivePrivacyControlLevel(c('permissive', 'banana', 'carrot'))

  # capture disclosure settings (nfilter)
  thr <- dsBase::listDisclosureSettingsDS()
  nfilter.tab <- thr$nfilter.tab
  privacyControlLevel <- thr$datashield.privacyControlLevel

  allowed_whitelist <- getOption("applyDS.allowed.functions")
  if (is.null(allowed_whitelist)) {
    allowed_whitelist <- getOption("default.applyDS.allowed.functions")
  }
  allowed_whitelist <-strsplit(allowed_whitelist, "\\s+")[[1]]

  # ---- resolve X ----
  if (!is.character(X.name)) {
    stop("X.name must be specified as a character string", call. = FALSE)
  }
  X <- eval(parse(text = X.name), envir = parent.frame())

  # ---- resolve INDEX factors ----
  if (is.null(INDEX.names.transmit)) {
    INDEX.factors <- character(0)
  } else {
    INDEX.factors <- unlist(strsplit(INDEX.names.transmit, split = ",", fixed = TRUE))
  }

  # ---- resolve FUN.name ----
  FUN.name <- unlist(strsplit(FUN.name.transmit, split = ",", fixed = TRUE))

  # ---- resolve FUN.pars ----
  if (!is.list(FUN.pars.transmit)) {
    # restore Base64 padding
    FUN.pars.transmit <- paste0(FUN.pars.transmit, strrep("=", (4 - nchar(FUN.pars.transmit) %% 4) %% 4))
    # decode Base64 -> JSON -> R object
    FUN.pars <- jsonlite::fromJSON(
      rawToChar(base64enc::base64decode(FUN.pars.transmit))
    )
  }

  num.factors <- length(INDEX.factors)
  use_grouping <- num.factors > 0
  #if (num.factors < 1) stop("At least one INDEX factor is needed", call. = FALSE)

  if (use_grouping) {
    # check equal lengths
    length.2.test <- length(X)
    for (g in seq_len(num.factors)) {
      active.factor.name <- INDEX.factors[g]
      active.factor <- eval(parse(text = active.factor.name), envir = parent.frame())
      if (length(active.factor) != length.2.test) {
        stop("The output variable and all indexing factors must be of equal length", call. = FALSE)
      }
    }

    # actionable INDEX list
    INDEX <- eval(parse(text = paste0("list(", INDEX.names.transmit, ")")), envir = parent.frame()) #or: paste(INDEX.factors, collapse = ",") instad of INDEX.names.transmit

    if (complete.cases) {
      # # ---- complete cases on X + INDEX only ----
      # df <- as.data.frame(cbind(X, do.call(cbind, INDEX)))
      # colnames(df) <- c(X.name, INDEX.factors)
      # df.complete <- df[stats::complete.cases(df), , drop = FALSE] # WHY?
      #
      # X.complete <- df.complete[, X.name]
      # INDEX.complete <- df.complete[, INDEX.factors, drop = FALSE]
      #
      # # ensure INDEX is a list of vectors (as tapply expects)
      # if (num.factors == 1) {
      #   INDEX.use <- list(INDEX.complete[, 1])
      #   names(INDEX.use) <- INDEX.factors
      # } else {
      #   INDEX.use <- lapply(seq_len(ncol(INDEX.complete)), function(i) INDEX.complete[, i])
      #   names(INDEX.use) <- colnames(INDEX.complete)
      # }


      # Remove missing values in X and all INDEX factors
      keep <- do.call(stats::complete.cases, c(list(X), INDEX))

      X.complete <- X[keep]

      # Subset each indexing factor
      INDEX.use <- lapply(INDEX, function(x) x[keep])
      names(INDEX.use) <- INDEX.factors

    } else {
      # Remove missing values in INDEX factors only
      keep <- do.call(stats::complete.cases, INDEX)

      X.complete <- X[keep]

      # Subset each indexing factor
      INDEX.use <- lapply(INDEX, function(x) x[keep])
      names(INDEX.use) <- INDEX.factors
    }

    # ---- disclosure trap on group sizes ----
    # could be dropped, if all allowed functions have this check...
    # # alternative: why not just drop those groups? (which would be in the spirit of dsHistogram)
    # # N.count <- tapply(X.complete, INDEX.use, base::length) # With complete.cases = FALSE, this would also count missing observations towards the disclosure threshold
    # N.count <- tapply(X.complete,INDEX.use,function(x) sum(!is.na(x)))
    # # min() works on arrays; ignore zero-sized groups (tapply doesn't create them anyway)
    # minN <- suppressWarnings(min(N.count, na.rm = TRUE))
    #
    # if (is.finite(minN) && minN < nfilter.tab && minN > 0) {
    #   stop(
    #     "Output cannot be returned to the client: at least one group defined by INDEX has < nfilter.tab non-missing observations.",
    #     call. = FALSE
    #   )
    # }
    # ---- disclosure trap on total group sizes ----
    N.total <- tapply(X.complete, INDEX.use, base::length)

    if (any(N.total > 0 & N.total < nfilter.tab, na.rm = TRUE)) {
      stop(
        "Output cannot be returned to the client: at least one group defined by INDEX has < nfilter.tab members.",
        call. = FALSE
      )
    }

    # ---- disclosure trap on non-missing observations ----
    if (!complete.cases) {
      N.valid <- tapply(
        X.complete, INDEX.use,
        function(x) sum(!is.na(x))
      )

      if (any(N.valid > 0 & N.valid < nfilter.tab, na.rm = TRUE)) {
        stop(
          "Output cannot be returned to the client: at least one group defined by INDEX has < nfilter.tab non-missing observations.",
          call. = FALSE
        )
      }
    }

  } else {
    # No grouping: apply FUN to whole vector
    if (complete.cases) {
      X.complete <- X[stats::complete.cases(X)]
    } else {
      X.complete <- X
    }
    INDEX.use <- NULL

    # ---- disclosure trap on total sample size ----
    N.total <- length(X.complete)

    if (N.total > 0 && N.total < nfilter.tab) {
      stop(
        "Output cannot be returned to the client: sample size < nfilter.tab.",
        call. = FALSE
      )
    }

    # ---- disclosure trap on non-missing observations ----
    if (!complete.cases) {
      N.valid <- sum(!is.na(X.complete))

      if (N.valid > 0 && N.valid < nfilter.tab) {
        stop(
          "Output cannot be returned to the client: number of non-missing observations < nfilter.tab.",
          call. = FALSE
        )
      }
    }

  }


  # ---- FUN.pars normalization / validation ----
  if (is.null(FUN.pars)) FUN.pars <- list()
  if (!is.list(FUN.pars)) {
    stop("FUN.pars must be a list (or NULL).", call. = FALSE)
  }

  FUN.name <- as.character(FUN.name)
  if (length(FUN.name) < 1L) {
    stop("FUN.name must be a character vector (length >= 1).", call. = FALSE)
  }

  multi_fun <- length(FUN.name) > 1L

  # If multiple functions: FUN.pars must be a named list with one branch per function.
  if (multi_fun) {
    if (length(FUN.pars) > 0 && (is.null(names(FUN.pars)) || any(names(FUN.pars) == ""))) {
      stop(
        "If FUN.name has length > 1, FUN.pars must be a *named* list with one element per function name.",
        call. = FALSE
      )
    }
    # Ensure each provided branch is itself a list (arguments)
    for (nm in names(FUN.pars)) {
      if (!is.list(FUN.pars[[nm]])) {
        stop(paste0("FUN.pars[['", nm, "']] must be a list of arguments."), call. = FALSE)
      }
    }
  } else {
    # Single function: allow either
    #   FUN.pars = list(arg1=..., arg2=...)
    # or FUN.pars = list(fname = list(...))
    if (!is.null(names(FUN.pars)) && length(FUN.pars) == 1L && names(FUN.pars) %in% FUN.name) { # list of list style
      if (!is.list(FUN.pars[[1]])) {
        stop(paste0("FUN.pars[['", names(FUN.pars), "']] must be a list of arguments."), call. = FALSE)
      }
     ## FUN.pars <- FUN.pars[[1]] # this would transform it to the simple list of arguments style
    } else {
      ### treat FUN.pars as direct arg list for the single FUN
      ### (already checked it's a list)
      # transform FUN.pars into the nested list of style list of fun name = list of arguments.
      FUN.pars <- stats::setNames(list(FUN.pars),FUN.name[1])
    }
  }

  out <- list()

  for (fn in FUN.name) {

    # ---- resolve FUN safely ----
    #if (!is.character(FUN.name) || length(FUN.name) < 1L) {
    #  stop("FUN.name must be a single character vector (length >=1)", call. = FALSE)
    #}
    # This does *not* bypass DataSHIELD controls: the client can only invoke
    # server-side aggregate functions that are whitelisted anyway. (in the correponding options in OPAL)

    # although this matches short name (histogramDS1) and long name (dsBase::histogramDS1)
    # short name must (?) be given in fn - or at least function pars must match the writing?
    idx <- grep(paste0("^(?:[^:]+::)?", fn, "$"), allowed_whitelist)
    if (length(idx) < 1L) {
      stop(paste0("Aggregate function '", fn, "' is not permitted. Current whitelist: ", paste0(allowed_whitelist,collapse=", ")), call. = FALSE)
    }
    if (length(idx) > 1L) {
      stop(paste0("Aggregate function '", fn, "' is ambiguous"), call. = FALSE)
    }
    qualified_fn <- allowed_whitelist[idx]

    parts <- strsplit(qualified_fn, "::", fixed = TRUE)[[1]]
    FUN <- tryCatch(
      getExportedValue(parts[1], parts[2]),
      error = function(e) NULL)
    if (is.null(FUN)) {
      stop(paste0("Allowed function '", qualified_fn, "' could not be resolved on the server"), call. = FALSE)
    }

    # ---- pick arguments for this function ----
    fn_args <- list()
      if (!is.null(FUN.pars[[fn]])) fn_args <- FUN.pars[[fn]]
      if (!is.list(fn_args)) {
        stop(paste0("FUN.pars[['", fn, "']] must be a list of arguments."), call. = FALSE)
      }

    # Wrap FUN to catch errors
    if (wrapErrors) {
      OLD_FUN <- FUN
      FUN <- function(...) {
        tryCatch(
          OLD_FUN(...),
          error = function(e) list(
            ValidityMessage = "Errors occurred.",
            ok = FALSE,
            error = conditionMessage(e),
            class = class(e)
            # optionally: call = conditionCall(e)
          )
        )
      }
    }

    if (use_grouping) {
      ## ---- run the generic tapply ----
      #res <- tapply(X.complete, INDEX.use, FUN, simplify=simplify, ...)
      # ---- run tapply, passing args to FUN ----
      res <- do.call(
        base::tapply,
        c(list(X = X.complete, INDEX = INDEX.use, FUN = FUN, simplify = simplify), fn_args)
      )

      # ---- tidy dimnames where possible ----
      # helper: tidy dimnames for arrays only
      tidy_dimnames <- function(obj, INDEX.factors, INDEX.use, num.factors) {
        dn <- dimnames(obj)
        if (!is.null(dn) && length(dn) == num.factors) {
          for (k in seq_len(num.factors)) {
            lvl <- dn[[k]]
            if (is.null(lvl)) lvl <- levels(factor(INDEX.use[[k]]))
            dn[[k]] <- paste0(INDEX.factors[k], ".", lvl)
          }
          dimnames(obj) <- dn
        }
        obj
      }
      res <- tidy_dimnames(res, INDEX.factors, INDEX.use, num.factors)

      if (array2DF) res <- array2DF(res)
    } else {
      # assumes the aggregate functions accept the vector as their first unnamed argument
      res <- do.call(FUN, c(list(X.complete), fn_args))

      if (array2DF) {
        res <- as.data.frame(res)
      } else {
        res <- as.array(res)
      }
      #if (array2DF) res <- lapply(res, function(x) lapply(x, as.data.frame))
    }

    # stable name for the branch
    stat_name <- sub("^([a-z])", "\\U\\1", fn, perl = TRUE)  # "mean" -> "Mean"

    # put each function under its own branch
    out[[stat_name]] <- res

  }

  return(out)
}
