#   Install Package:           'Ctrl + Shift + B'
#   Check Package:             'Ctrl + Shift + E'
#   Test Package:              'Ctrl + Shift + T'

#' @title tapplyDS_any
#' @description
#' Generic grouped aggregate on the server using whitelisted aggregate functions.
#' This function applies one or more aggregate functions to a vector `X`
#' grouped by one or more factor variables, analogous to base::tapply,
#' but executed entirely server-side.
#' @param X.name character, name of vector to summarise (e.g. "D$BMI")
#' @param INDEX.names.transmit character, comma-separated factor names (e.g. "D$SEX,D$CENTER")
#' @param FUN.name character, one or more aggregate function names
#' @param ... additional arguments passed to the aggregate functions.
#' @return
#' A named list with one element per aggregate function.
#' Each element contains the grouped aggregate result as returned by `tapply`.
#' @examples
#' \dontrun{
#' # server-side example (illustrative)
#' D$BMI <- rnorm(200)
#' D$SEX <- factor(rep(c("male", "female"), each = 100))
#' D$COUNTRY <- factor(rep(c("DE", "FR"), times = 100))
#'
#' tapplyAggregateMethodDS(
#'   X.name = "D$BMI",
#'   INDEX.names.transmit = "D$SEX,D$COUNTRY",
#'   FUN.name = c("meanDS", "varDS")
#' )
#' }
#' @export
tapplyAggregateMethodDS <- function(X.name, INDEX.names.transmit, FUN.name.transmit, FUN.pars.transmit = list(), simplify=FALSE, array2DF=FALSE, wrapErrors=TRUE) {

  # Check Privacy Control Level.
  dsBase::checkPermissivePrivacyControlLevel(c('permissive', 'banana', 'carrot'))

  # capture disclosure settings (nfilter)
  thr <- dsBase::listDisclosureSettingsDS()
  nfilter.tab <- thr$nfilter.tab
  privacyControlLevel <- thr$datashield.privacyControlLevel

  # #################
  # # remove this in production code
  # # "length" instead of "lengthDS" - the latter does not operate on a vector object but on a string
  # options(applyDS.allowed.functions = c(
  #   "base::length", "dsBase::corDS", "dsBase::covDS",  "dsBase::rowColCalcDS", "dsBase::meanDS", "dsBase::meanSdGpDS",
  #   "dsBase::varDS", "dsBase::histogramDS1", "dsBase::histogramDS2", "dsBase::quantileMeanDS", "dsBase::numNaDS",
  #   "dsBase::table1DDS", "dsBase::boxPlotGG_data_Treatment_numericDS", "dsBase::boxPlotGGDS", "dsBase::isValidDS","dsBase::classDS"))
  # ###################

  # allowed_whitelist <- DSI::datashield.methods(conns, type = "aggregate")
  # ^^ not possible on server
  allowed_whitelist <- getOption("applyDS.allowed.functions")
  if (is.null(allowed_whitelist)) {
    allowed_whitelist <- getOption("default.applyDS.allowed.functions")
    allowed_whitelist <-strsplit(allowed_whitelist, "\\s+")[[1]]
  }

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

    # ---- complete cases on X + INDEX only ----
    df <- as.data.frame(cbind(X, do.call(cbind, INDEX)))
    colnames(df) <- c(X.name, INDEX.factors)
    df.complete <- df[stats::complete.cases(df), , drop = FALSE] # WHY?

    X.complete <- df.complete[, X.name]
    INDEX.complete <- df.complete[, INDEX.factors, drop = FALSE]

    # ensure INDEX is a list of vectors (as tapply expects)
    if (num.factors == 1) {
      INDEX.use <- list(INDEX.complete[, 1])
      names(INDEX.use) <- INDEX.factors
    } else { # that should be tested?
      INDEX.use <- lapply(seq_len(ncol(INDEX.complete)), function(i) INDEX.complete[, i])
      names(INDEX.use) <- colnames(INDEX.complete)
    }

    # ---- disclosure trap on group sizes ----
    # probably this can be dropped, if all allowed functions have this check... does tapplyDS do this this way?
    # or should we just drop those groups?
    N.count <- tapply(X.complete, INDEX.use, base::length)
    # min() works on arrays; ignore zero-sized groups (tapply doesn't create them anyway)
    minN <- suppressWarnings(min(N.count, na.rm = TRUE))

    if (is.finite(minN) && minN < nfilter.tab && minN > 0) {
      stop(
        "Output cannot be returned to the client: at least one group defined by INDEX has < nfilter.tab members.",
        call. = FALSE
      )
    }
  } else {
    # No grouping: apply FUN to whole vector
    X.complete <- X[stats::complete.cases(X)]
    INDEX.use <- NULL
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
      FUN.pars <- setNames(list(FUN.pars),FUN.name[1])
    }
  }

  out <- list()

  for (fn in FUN.name) {

    # ---- resolve FUN safely ----
    #if (!is.character(FUN.name) || length(FUN.name) < 1L) {
    #  stop("FUN.name must be a single character vector (length >=1)", call. = FALSE)
    #}
    # This does *not* bypass DataSHIELD controls: the client can only invoke
    # server-side aggregate functions that are whitelisted anyway.
    ## maybe one could send the connection back to the server. if the object cannot be tempered with, and if still functional, the whitelisted functions could be determined then by the server..... but it is messed up

    #EXPERIMENT IDEA--- debug again the aggregate until you get to the point where name allowance is checked... can this be skipped???
    #FUN <- tryCatch(match.fun(FUN.name), error = function(e) NULL)
    #if (is.null(FUN)) {
    #  stop(paste0("ERROR: FUN.name='", FUN.name, "' is not a resolvable function on the server"), call. = FALSE)
    #}
    # if (!fn %in% allowed_whitelist) {
    #   stop(
    #     paste0("Aggregate function '", fn,
    #            "' not permitted under current DataSHIELD disclosure settings"),
    #     call. = FALSE
    #   )
    # }

    # although this matches short name (histogramDS1) and long name (dsBase::histogramDS1)
    # short name must (?) be given in fn - or at least function pars must match the writing?
    # - but this might not be possible due to DataSHIELD parser
    idx <- grep(paste0("^(?:[^:]+::)?", fn, "$"), allowed_whitelist)
    if (length(idx) != 1L) {
      stop(paste0("Aggregate function '", fn, "' is not permitted or is ambiguous"), call. = FALSE)
    }
    qualified_fn <- allowed_whitelist[idx]

    parts <- strsplit(qualified_fn, "::", fixed = TRUE)[[1]]
    FUN <- tryCatch(
      getExportedValue(parts[1], parts[2]),
      error = function(e) NULL)
    #FUN <- tryCatch(match.fun(qualified_fn), error = function(e) NULL)
    if (is.null(FUN)) {
      stop(paste0("Allowed function '", qualified_fn, "' could not be resolved on the server"), call. = FALSE)
    }

    ###############
    # ---- pick arguments for this function ----
    fn_args <- list()
    #if (multi_fun) {  # instead of two branches here we could just transform above into a consistent multi_fun format!!^^^^^^^^^^
      if (!is.null(FUN.pars[[fn]])) fn_args <- FUN.pars[[fn]]
      if (!is.list(fn_args)) {
        stop(paste0("FUN.pars[['", fn, "']] must be a list of arguments."), call. = FALSE)
      }
    #} else {
    #  fn_args <- FUN.pars
    #}
    #################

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
