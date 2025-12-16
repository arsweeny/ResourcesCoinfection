# Output clean INLA summaries 

clean.INLA <- function(x) {
  require(magrittr)
  require(tidyverse)
  require(ggregplot)
  require(INLA)
  if(is.null(x$FinalModel$summary.random)){
    sols <- x$FinalModel$summary.fixed  ## pull out relevant info from model summary
    Rcovs <- x$FinalModel$summary.hyperpar[1,]
    response <- x$FinalFormula %>% as.character() %>% unlist %>% .[2]
    fixed <- data.frame(row.names(sols), sols, row.names = NULL)  ## convert to dataframes with the row.names as the first col
    #residual <- data.frame(row.names(Rcovs), Rcovs, row.names = NULL)
    names(fixed)[names(fixed) == "row.names.sols."] <- "Term"  ## change the columns names to variable, so they all match
    #names(residual)[names(residual) == "row.names.Rcovs."] <- "Term" 
    fixed$Effect <- "fixed"  ## add ID column for type of effect (fixed, random, residual)
    #residual$Effect <- "residual"
    pValues = ggregplot::INLAPValue(x$FinalModel, Vars=fixed$Term) %>% unlist
    #residual[1,1] <- "residual"
    fixed %<>% 
      mutate(pINLA=pValues)
    modelDF <- as.data.frame(fixed)  %>%   # merge it all together
      rename(Lower=`X0.025quant`, Upper=`X0.975quant`, Mid = `X0.5quant`, Estimate=mean, Mode=mode) %>% 
      mutate(Sig= ifelse((Lower<0&Upper<0)|(Lower>0&Upper>0),"*","") %>% as.character()) %>% 
      mutate(Sig2=case_when(pINLA <=0.001 ~ "***",
                            pINLA >0.001 & pINLA <0.01 ~ "**",
                            pINLA >=0.01 & pINLA <0.05 ~ "*", 
                            pINLA >=0.05 & pINLA <0.1 ~ ".", 
                            pINLA > 0.1 ~ "", 
                            is.na(pINLA) ~ "") %>% as.character()) %>% 
      mutate(Response=response)
    #select(Term, Estimate, Lower, Upper, Mode, Sig, Effect)
    return(modelDF)
    
  } else{
  sols <- x$FinalModel$summary.fixed  ## pull out relevant info from model summary
  Rcovs <- x$FinalModel$summary.hyperpar[1,]
  Gcovs <- x$FinalModel$summary.hyperpar[-1,]
  fixed <- data.frame(row.names(sols), sols, row.names = NULL)  ## convert to dataframes with the row.names as the first col
  response <- x$FinalFormula %>% as.character() %>% unlist %>% .[2]
  #residual <- data.frame(row.names(Rcovs), Rcovs, row.names = NULL)
  #random <- data.frame(row.names(Gcovs), Gcovs, row.names = NULL)
  names(fixed)[names(fixed) == "row.names.sols."] <- "Term"  ## change the columns names to variable, so they all match
  #names(residual)[names(residual) == "row.names.Rcovs."] <- "Term" 
  #names(random)[names(random) == "row.names.Gcovs."] <- "Term" 
  fixed$Effect <- "fixed"  ## add ID column for type of effect (fixed, random, residual)
  #residual$Effect <- "residual"
  #random$Effect <- "random"
  pValues = ggregplot::INLAPValue(x$FinalModel, Vars=fixed$Term) %>% unlist
  #residual[1,1] <- "residual"
 # random[1,1] <- str_split(random[1,1], "for ")[[1]][2]
  fixed %<>% 
    mutate(pINLA=pValues)
  modelDF <- as.data.frame(fixed)  %>%   # merge it all together
    rename(Lower=`X0.025quant`, Upper=`X0.975quant`, Mid = `X0.5quant`, Estimate=mean, Mode=mode) %>% 
    mutate(Sig= ifelse((Lower<0&Upper<0)|(Lower>0&Upper>0),"*","") %>% as.character()) %>% 
    mutate(Sig2=case_when(pINLA <=0.001 ~ "***",
                          pINLA >0.001 & pINLA <0.01 ~ "**",
                          pINLA >=0.01 & pINLA <0.05 ~ "*", 
                          pINLA >=0.05 & pINLA <0.1 ~ ".", 
                          pINLA > 0.1 ~ "", 
                          is.na(pINLA) ~ "") %>% as.character()) %>% 
    mutate(Response=response)
    #select(Term, Estimate, Lower, Upper, Mode, Sig, Effect)
  return(modelDF)
  }
} 
