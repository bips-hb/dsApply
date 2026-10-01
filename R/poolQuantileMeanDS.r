poolQuantileMeanDS <- function(quants, extras) {
  # quants: list(server -> named numeric vector with 5%,...,Mean)
  # extras: list(LengthDS = list(server -> <named vector/array>),
  #              NumNaDS  = list(server -> <named vector/array>))

  lengths <- extras[["Length"]]  #LengthDS
  numNAs <- extras[["NumNaDS"]]

  weights <- mapply(function(len,nNa) len-nNa, lengths, numNAs, SIMPLIFY=TRUE)
  keep <- is.finite(weights) & weights > 0
  quants <- quants[keep]
  weights <- weights[keep]
  if (sum(keep) == 0) {
    return(setNames(rep(NA_real_, length(quants[[1]])), names(quants[[1]])))
  }

  Q <- do.call(rbind, quants)
  pooled <- colSums(Q * weights) / sum(weights)
  names(pooled) <- colnames(Q)
  pooled
}
