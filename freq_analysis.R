library("lmomco")
library("RPostgres")
library("scales")
library(tidyhydat)
library(tidyverse)

stations = c("08EF001")

# stations = c( "08HA001", "08HA003", "08HA016", "08HB003")
# stations = c("10EA002", "10EB002", "10EB001", "10HA002", "10EA003")

distributions = c("gev","lp3", "wak", "glo")

FrequencyAnalysis <- function( series, distribution, nep = nonexceeds() ) {

  # library(lmomco)

    distribution <- tolower(distribution)
    transformed <- FALSE
    
  # add log Pearson Type 3 to list of distributions supported
  # by lmomco package
    base.dist <- c('lp3', dist.list())
  
    if( any(distribution %in% base.dist) ) {
        
        # log transform series 
        if( distribution == 'lp3' ) {
            series <- log10(series)
            transformed <- TRUE
            distribution <- 'pe3'
        }
        
        # compute L-moments
        samLmom <- lmom.ub(series)
    
        # estimate distribution parameters
        distPar <- lmom2par(samLmom, type = distribution)
    
        # compute quantiles for nonexceedances
        quant <- par2qua(f = nep, para = distPar)
            
        if( distribution == 'pe3' & transformed ) {
            distribution <- 'lp3'
            quant <- 10^quant
        }
        
        # return result as list object
        return(
            list(
                distribution = list(
                    name = distribution,
                    logTransformed = transformed,
                    parameters = distPar),
                output = data.frame(nep = nep, rp = prob2T(nep), estimate = quant) 
            ) )
            
    } else {
        stop(
            sprintf('Distribution \'%s\' not recognized!', distribution))
    }
}

BootstrapCI <- function(series, distribution, n.resamples = 1E3, nep = nonexceeds(), ci=0.95) {

  # compute frequency analysis
  fa <- FrequencyAnalysis(series = series, distribution = distribution, nep = nep)
  
  # extract fitted model parameters and flag as to whether the 
  # distribution is based on log transformed data
    base.params <- fa$distribution$parameters
    isTransformed <- fa$distribution$logTransformed
    
    # create output matrices to store parameter sets and quantile estimates
    param.sets <- matrix(NA, nrow = n.resamples, ncol = length(base.params$para))
    quantile.estimates <- matrix(NA, nrow = n.resamples, ncol = length(nep), 
                dimnames = list(NULL, nep) ) 
    
    # begin bootstrapping procedure
    for(i in 1:n.resamples) {
    
        valid.moments <- FALSE
    j <- 0
    
    # allow up to 20 re-tries to re-sample 
    while(!valid.moments & j < 20) {  
      
      # sample 'n' random variates from base distribution
          data <- rlmomco(n = length(series), base.params)
            
          # compute sample l-moments
      sample.moms = lmom.ub(data)
        
      valid.moments <- are.lmom.valid(sample.moms)
      j <- j + 1
    }
    
    # error handling
        if(!valid.moments) {
       stop("Bootstrapping failed to sample valid l-moments")
        } else {
      # estimate distribution parameters
          dist.par <- lmom2par(sample.moms, base.params$type)
        
          # store the distribution parameters
          param.sets[i,] <- dist.par$para
  
          # estimate quantiles at NEP
          estimated <- qlmomco(nep, dist.par)
        
      # convert quantile estimates to real values if
      # distribution was transformed
          if(isTransformed) estimated <- 10^estimated
        
          # store the quantiles at the desired AEP values
          quantile.estimates[i,] <- estimated
      } 
  
    }
  
  # now calculate confidence limits for quantiles
  p <- c((1-ci)/2, (1+ci)/2)
  ci <- sapply(colnames(quantile.estimates), 
               FUN=function(x){
                quantile(quantile.estimates[,x], probs=p, na.rm=TRUE)})

    # now return list object containing output
    return(
        list(
              ci = data.frame(
                nonexceed_prob = nep,
                lower = as.vector(ci[1,]),
                true = fa$output$estimate,
                upper = as.vector(ci[2,]) ),
              parameters = param.sets,
              quantiles = quantile.estimates)
  )
  
}


frequencyPlot <- function(series, ci, stn_num, distribution, file_name, svg) {
  

  bwpeaks <- data.frame(PROB = pp(series, sort = FALSE), FLOW = series)
#  xbreaks <- c(0.003,0.0476,0.091,0.2,0.5,0.8,0.9,0.95,0.98,0.99,0.995, 0.998)
  xbreaks <- c(0.091,0.2,0.5,0.8,0.9,0.95,0.98,0.99,0.995)
  log.range <- log10(range(series, ci[,-1], na.rm = TRUE))
  lower <- 10^floor(log.range[1])
  upper <- 10^ceiling(log.range[2])
  cap <- lower
  ybreaks <- NULL
  
  while(!is.na(cap)&& !is.na(upper) && cap < upper) {
    ybreaks <- c(ybreaks, seq(cap, cap*9, by = cap))
    cap <- cap * 10
  }



  # now plot

  # pdf(file_name)
  title2 = paste("Annual Peak Instantaneous Flow \nStation:", stn_num," - Distribution: ",dist, sep="")

  plotted = ggplot(bwpeaks) + 
              geom_point(aes(x=PROB, y=FLOW)) + 
              theme_grey() + 
              scale_y_continuous(trans="log10", breaks=ybreaks, name= expression("Discharge (m"^3*"/s)")) +
              scale_x_continuous(trans=probability_trans(distribution= "logis"),
                                 breaks=xbreaks, labels=signif(prob2T(xbreaks), digits=4),
                                 name="Return period [yrs]") +
              ggtitle(title2) +
              geom_ribbon(data=ci, aes(x=nonexceed_prob, ymin=lower, ymax=upper), fill="darkgrey", alpha=0.3) +
              geom_line(data=ci, aes(x=nonexceed_prob, y=true), color="red")
  
  # pdf(file_name)
  #  print(plotted)
  # dev.off()
  print(plotted)
  ggsave(svg_name, plot=plotted, width=10, height=5)
  ggsave(file_name, plot=plotted, width=10, height=5)
  
  }

for (stn in stations) {

  station <- hy_stations(station_number = stn)
  stn_name <- station$STATION_NAME


  annual_stats <- hy_annual_stats(station_number = stn)
  instant_peaks <- hy_annual_instant_peaks(station_number = stn)

  daily_peaks_data <- annual_stats |>
    filter(Sum_stat == "MAX" & Parameter == "Flow") |>
    select(year = Year, daily_peak = Value)

  instant_peaks_data <- instant_peaks |>
    filter(Parameter == "Flow", PEAK_CODE == "MAX") |>
    mutate(year = year(Datetime)) |>
    select(year, instant_peak = Value, inst_code = Symbol, inst_datetime = Datetime)

  # Combine the data with left join to keep all daily peaks
  combined_peaks <- daily_peaks_data |>
    left_join(instant_peaks_data, by = "year") |>
    arrange(year)

  # Graph the relationship
  id_graph <- GraphIDRatio(combined_peaks)
  print(id_graph)

  # Fill missing instantaneous peaks using linear regression

  filled_peaks <- combined_peaks |>
    select(year, daily_peak, instant_peak, inst_code, inst_datetime) |>
    IDLinearRegression() |>
    select(year, dmax = daily_peak, imax = instant_peak, inst_code, inst_datetime) |> # nolint
    arrange(desc(year))


    i_peak <- filled_peaks$imax


  for (dist in distributions) {

    # dist = "gev"

    # MacOS setup
    # graph_filename = paste("C:/2121-Data/wsc/tmp/graphs", stn,"-", dist, "-fa.pdf", sep = "")
    # svg_name = paste(""C:/2121-Data/wsc/tmp/graphs", stn,"-", dist, "-fa.svg", sep = "")

    graph_filename = paste("/home/dj//wsc/tmp/graphs", stn,"-", dist, "-fa.pdf", sep = "")
    svg_name = paste("/home/dj//wsc/tmp/graphs/", stn,"-", dist, "-fa.svg", sep = "")
        
    fa = FrequencyAnalysis(series=i_peak, distribution=dist)
    bst_ci = BootstrapCI(series=i_peak, distribution=dist,  ci=0.90)

    frequencyPlot(series=i_peak, ci=bst_ci$ci, stn_num=stn, distribution=dist, file_name=graph_filename, svg=svg_name)
  }

}


# source("C:/DJ-2016/code/r-stats/freq_analysis.R")