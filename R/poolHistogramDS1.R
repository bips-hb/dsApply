poolHistogramDS1 <- function(ranges){

  # list to matrix
  ranges_mat <- do.call(rbind, ranges)
  colnames(ranges_mat) <- c("min", "max")

  # get global range
  ranges_global <- c(min(ranges_mat[,"min"], na.rm=TRUE), max(ranges_mat[,"max"], na.rm=TRUE))
  names(ranges_global) <- c("min", "max")

  return(ranges_global)
}