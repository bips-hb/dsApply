poolVarDS <- function(server_results){

  if (!is.list(server_results) || length(server_results) == 0L) {
    stop("server_results must be a non-empty list", call. = FALSE)
  }

  required <- c("Sum", "SumOfSquares", "Nmissing", "Nvalid", "Ntotal", "ValidityMessage")

  # Keep only elements that look like valid meanDS outputs (malformed are treated as invalid)
  ok_shape <- vapply(
    server_results,
    function(x) is.list(x) && all(required %in% names(x)),
    logical(1)
  )

  Nstudies <- length(server_results)
  server_results_ok <- server_results[ok_shape]

  if (length(server_results_ok) > 0L) {
    DT <- data.table::rbindlist(server_results_ok, idcol = "server", fill = TRUE)

    # Drop invalid analyses
    DT_valid <- DT[grepl("^VALID", DT$ValidityMessage) & !is.na(DT$Nvalid) & DT$Nvalid > 0L]

    Nstudies_included <- nrow(DT_valid)
    Nstudies_invalid <- Nstudies - Nstudies_included

    PoolValidityMessage <- if (Nstudies_invalid > 0L) {
      paste0("INVALID STUDIES: ", Nstudies_invalid)
    } else {
      "VALID POOLED ANALYSIS"
    }
  }

  # If everything is malformed or no valid studies, return dummy
  if (length(server_results_ok) == 0L || Nstudies_included == 0L) {
    return(list(
      Sum = NA_real_,
      SumOfSquares = NA_real_,
      Nmissing = NA_integer_,
      Nvalid = 0L,
      Ntotal = 0L,
      ValidityMessage = "NO VALID SERVER RESULTS"
    ))
  }
  DT_valid$EstimatedVar <- DT_valid$SumOfSquares/(DT_valid$Ntotal-1) - (DT_valid$Sum^2)/(DT_valid$Nvalid*(DT_valid$Nvalid-1))

  # Pool results
  GlobalNvalid <- sum(DT_valid$Nvalid, na.rm = TRUE)
  GlobalVar <- sum(DT_valid$SumOfSquares, na.rm = TRUE)/(GlobalNvalid-1) - (sum(DT_valid$Sum, na.rm = TRUE)^2)/(GlobalNvalid*(GlobalNvalid-1))

  # Return pooled result
  list(
    EstimatedVar = GlobalVar,
    Nmissing = sum(DT_valid$Nmissing, na.rm = TRUE),
    Nvalid   = GlobalNvalid,
    Ntotal   = sum(DT_valid$Ntotal,   na.rm = TRUE),
    ValidityMessage = PoolValidityMessage
  )
  # also Sum and SumOfSquares are available and could be pooled
  # dsBaseClient function would also return number of studies, and has parameter to return split/combined/both

}
