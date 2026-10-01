poolTable1DDS <- function(pool_res=NULL, type='combine', warningMessage=TRUE, datasources=NULL){

  stdnames <- names(pool_res)

  # extract contingency (count) tables and validity information for each study
  countTables <- vector("list", length(pool_res))
  validityInfo <- vector("list", length(pool_res))
  for(i in seq_along(pool_res)){
    countTables[[i]] <- t(pool_res[[i]][[1]])
    colnames(countTables[[i]]) <- "somename"
    validityInfo[[i]] <- pool_res[[i]][[2]]
  }
  names(countTables) <- stdnames
  names(validityInfo) <- stdnames

  # first check if any study is invalid - if yes then only add up the outer columns (i.e. the total)
  invalids <- which(unlist(validityInfo) == "invalid table - invalid counts present")

  # generate the pooled counts table
  pooledCounts <- countTables[[1]]
  pooledCounts[,1] <- 0
  for(i in seq_along(pool_res)){
    pooledCounts <- pooledCounts + countTables[[i]]
  }
  if(length(invalids > 0)){
    pooledCounts[1:(dim(pooledCounts)[1])-1, 1] <- NA
  }

  # percentage tables (one for each study)
  percentageTables <- vector("list", length(pool_res))
  for(i in seq_along(pool_res)){
    temp <- countTables[[i]]
    totalIdx <- dim(countTables[[i]])[1]
    temp[,1] <- round((countTables[[i]][,1]/countTables[[i]][totalIdx,1])*100,2)
    percentageTables[[i]]  <- temp
  }
  names(percentageTables) <- stdnames

  # generate the pooled counts table
  if(length(invalids > 0)){
    pooledPercentages <- percentageTables[[1]]
    pooledPercentages[1:(dim(pooledCounts)[1])-1, 1] <- NA
  }else{
    pooledPercentages <- round((pooledCounts/pooledCounts[dim(pooledCounts)[1], 1])*100,2)
  }

  if(length(invalids > 0)){
    if(warningMessage){
      message(paste0("WARNING: Invalid tables from '", paste(stdnames[invalids], collapse=", "), "' !\n         Only total values are returned in the output table(s)."))
    }
    validityValue <- paste0("Invalid tables from '", paste(stdnames[invalids], collapse=", "), "'!")
  } else {
      validityValue <- "All tables are valid!"
  }

  list(split=list(counts=countTables, percentages=percentageTables, validity=validityValue),
       combined=list(counts=pooledCounts, percentages=pooledPercentages, validity=validityValue))
}
