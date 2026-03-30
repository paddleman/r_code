library("lmomco")
library("RPostgres")
#library("fitdistrplus")
# library("PearsonDS")
# library(tidyverse)
library(ggplot2)
library(plyr)
library(tidyr)

ggplotRegression <- function(fit) {
  
  require(ggplot2)
  
  ggplot(fit$model, aes_string(x = names(fit$model)[2], y = names(fit$model)[1])) + 
    geom_point() +
    stat_smooth(method = "lm", col = "red") +
    labs(title = paste("Adj R2 = ",signif(summary(fit)$adj.r.squared, 5),
                       "Intercept =",signif(fit$coef[[1]],5 ),
                       " Slope =",signif(fit$coef[[2]], 5),
                       " P =",signif(summary(fit)$coef[2,4], 5)))
}


# stations = c( "08NK026", "08NK020", "08NK028", "08NK022", "08NK018", "08NK019")
# stations = c("10BE009", "10BE004", "10CD003","10CD004","10CD005" )
# stations = c( "08EF001","08EF005", "08EG012", "08FF003", "08EG018","08EG011", "08EG006")
# stations = c( "07GE007", "07GE003", "07GD002", "08GD004", "07GD001")

# stations = c( "10AC005", "08CD001")

# stations = c(  "08FF001", "08FF003", "08FF002", "08EF001", "08EF005", "08EG011", "08EG012", "08EG018", "08EG006")

# stations = c(  "08FF001", "08FF003", "08FF002")


# stations = c("08GA061", "08GA010", "08GA012", "08GA013", "08MH141", "08GA005")

# stations = c("08DB013", "08DC006", "08EG017", "08CG006", "08CG001", 
#             "08CG004", "08EB004", "08DB014", "08DB010", "09AA010", 
#             "08CG005", "08DB001", "08DB012")

stations = c("08DA005")
 


# create an PostgreSQL instance and create one connection.
drv = RPostgres::Postgres()
# open the connection using user, passsword, etc., as
con <- dbConnect(drv, dbname = "wsc_20230505", user = "postgres", password = "postgres", host = "localhost", port = 5432)

for (stn in stations) {
    i_peak_sql = sprintf("SELECT s.station_number, s.station_name, i.year AS year, i.peak AS instant FROM public.stations s JOIN public.annual_instant_peaks i ON s.id = i.station_id WHERE s.station_number = '%s' AND i.data_type = 'Q' AND i.peak_code = 'H'" , stn)
  
    d_max_sql = sprintf("SELECT s.station_number, a.year AS year, a.max AS peak FROM public.stations s JOIN public.annual_statistics a ON  s.id = a.station_id WHERE s.station_number = '%s' AND a.data_type = 'Q'",stn)

    combined_sql =sprintf("WITH x AS (SELECT s.station_number AS num, a.year AS yr1, a.max AS daily FROM public.stations s JOIN public.annual_statistics a ON  s.id = a.station_id WHERE s.station_number = '%s' AND a.data_type = 'Q'), y AS (SELECT s.station_number, i.year AS yr2, i.peak AS instant FROM public.stations s JOIN public.annual_instant_peaks i ON  s.id = i.station_id WHERE s.station_number = '%s' AND i.data_type = 'Q' AND i.peak_code = 'H') SELECT x.num, x.yr1, x.daily, y.instant FROM x LEFT JOIN y ON x.yr1 = y.yr2", stn, stn)

     instant_data <- dbGetQuery(con, i_peak_sql)
     daily_data <- dbGetQuery(con, d_max_sql)
     combined <- dbGetQuery(con, combined_sql)


  
### set local variables
## Instaneous Peak Data


station <- instant_data$station_number
name <- instant_data$station_name[1]
instant_year <- instant_data$year
instant_peak <- instant_data$instant
i_peak <- na.omit(instant_peak)
inst_data <- na.omit(data.frame(station, instant_year,instant_peak))

## Daily Peak Data
station_daily <- daily_data$station_number
daily_year <- daily_data$year
daily_max <- daily_data$peak
# omit null values
d_max <- na.omit(daily_data$peak)

day_data <- na.omit(data.frame(station_daily, daily_year,daily_max))

## Both Instaneous and Daily Data

c_num <- combined$num
c_year <- combined$yr1
c_daily <- combined$daily

c_instant <- combined$instant

c_data <- data.frame(c_num,c_year,c_daily,c_instant)
cleaned_c <- c_data %>% drop_na(c_daily)


### linear regression of i/d ratio and apply it to na values in i
# new_c = adply(cleaned_c, 1, function(x) {
#     if(!is.na(x$c_instant)){
#       ratio = x$c_instant/x$c_daily
#       data.frame(ratio)
#     }
#   })
# 
# i_d_average = mean(new_c$ratio)

### try linear regression for I:D ####

regr_inst = lm(c_instant~c_daily, cleaned_c)


regr_var = summary(regr_inst)
#extract m and b ( equation y= mx +b)

m = coef(regr_var)[2,"Estimate"]
B = coef(regr_var)[1,"Estimate"]


## fill missing instantaneous with regression equation 

filled = adply(cleaned_c,1, function(x) {
  instant = x$c_instant
  daily = x$c_daily
  
  if(is.na(instant)) {
    i_max = m*daily + B
  } else {
    i_max = x$c_instant
  }
  i_max_peaks=round(i_max,digits=2)
  data.frame(i_max_peaks)
}
)

#print(ggplotRegression(regr_inst))

### complete missing instantaneous data with average I:D ratio

# filled = adply(cleaned_c,1, function(x) {
#   instant = x$c_instant
#   daily = x$c_daily
#     if(is.na(instant)) {
#         #i_peak = x$c_instant
#         i_max = x$c_daily*i_d_average
#       } else {
#         i_max = x$c_instant
#         #i_peak = x$c_daily*i_d_average
#       }
#     i_max_peaks=round(i_max,digits=2)
#     data.frame(i_max_peaks)
#   }
# )
# 



## Compute L-moments

i_peak = filled$i_max_peaks
i_year = filled$c_year
d_max = filled$c_daily

 
  lmr_inst <- lmom.ub(i_peak)
  lmr_daily <- lmom.ub(d_max)
  
  list_lmoms_inst <- lmoms(i_peak)
  list_lmoms_daily <- lmoms(d_max)
  
  
  
  ## Probability Weighted Moments
  
  # pwm_inst <- lmom2pwm(list_lmoms_inst)
  # pwm_daily <- lmom2pwm(list_lmoms_daily)
  
  # print('PWM Instantaneous')
  # print(pwm_inst)
  # print('PWM Daily')
  # print(pwm_daily)
  
  
  ### parmeters for the distributions
  ## Instaneous Peak
  
  # GEV
  # gev_params = lmom2par(list_lmoms_inst, type='gev')
  # print('GEV Parameters Instantaneous')
  # print(gev_params)
  
  # print('GEV Parameters PWM')
  # gev_pwm_params = lmom2par(pwm_inst, type='gev')
  # print(gev_pwm_params)
  
  
  
  
  
  log_inst <- log10(i_peak)
  log_daily <- log10(d_max)
  
  
  
  # lpear_inst <- lmom.ub(log_inst)
  # lpear_daily <- lmom.ub(log_daily)
  
  lpear_inst <- lmoms(log_inst)
  lpear_daily <- lmoms(log_daily)

    
    # # # # # # # 2,5,10,20,25,50,100,200,300,400,500,1000
  prob <- c(0.5,0.8,0.9,0.95,0.96,0.98,0.99,0.995,0.998,0.999)
  ret_period <- c(2,5,10,20,25,50,100,200,500,1000)
  
  # # stn_num <- src_data$STATION_NUMBER[1]
  # # stn_name <- src_data$STATION_NAME[1]
  
  
  
  f_wak_inst <- quawak (prob,parwak(lmr_inst))
  f_wak_inst = round(f_wak_inst, digits=2)
  
  f_gum_inst <- quagum (prob,pargum(lmr_inst))
  f_gum_inst = round(f_gum_inst, digits=2)
  
  
  f_gev_inst <- quagev (prob,pargev(lmr_inst))
  f_ln3_inst <- qualn3 (prob,parln3(lmr_inst))
  f_lpe3_inst <- quape3 (prob,parpe3(lpear_inst))
  f_wei_inst <- quawei (prob,parwei(lmr_inst))
  f_glo_inst <- quaglo (prob,parglo(lmr_inst))
  inst_lpeIII <- 10^(f_lpe3_inst)
  f_gev_inst = round(f_gev_inst, digits=2)  
  f_ln3_inst = round(f_ln3_inst, digits=2)
  f_wei_inst = round(f_wei_inst, digits=2)
  f_glo_inst = round (f_glo_inst, digits=2)
  inst_lpeIII = round(inst_lpeIII, digits=2)
  

  f_gum_daily = quagum (prob,pargum(lmr_daily))
  f_wak_daily = quawak (prob,parwak(lmr_daily))
  f_gev_daily = quagev (prob,pargev(lmr_daily))
  f_ln3_daily = qualn3 (prob,parln3(lmr_daily))
  f_lpe3_daily = quape3 (prob,parpe3(lpear_daily))
  f_wei_daily = quawei (prob,parwei(lmr_daily))
  f_glo_daily = quaglo (prob,parglo(lmr_daily))
  daily_lpeIII = 10^(f_lpe3_daily)
  
  f_gum_daily = round(f_gum_daily, digits=2)
  f_wak_daily = round(f_wak_daily, digits=2)
  f_gev_daily = round(f_gev_daily, digits=2)
  f_ln3_daily = round(f_ln3_daily, digits=2)
  f_lpe3_daily = round(f_lpe3_daily, digits=2)
  f_wei_daily = round(f_wei_daily, digits=2)
  f_glo_daily = round(f_glo_daily, digits=2)
  daily_lpeIII = round(daily_lpeIII, digits=2)
 
  # *****************************************
  # CDF Instantaneous - gives estimate Prob of non-excedeence
  # for each peak instant flow
  
  prob_gev_inst = round(cdfgev(i_peak, pargev(lmr_inst)), digits = 4)
  prob_ln3_inst = round(cdfln3(i_peak, parln3(lmr_inst)), digits = 4)
  prob_glo_inst = round(cdfglo(i_peak, parglo(lmr_inst)), digits = 4)
  prob_wak_inst = round(cdfwak(i_peak, parwak(lmr_inst)), digits = 4) 
  prob_gum_inst = round(cdfgum(i_peak, pargum(lmr_inst)), digits = 4)
  prob_wei_inst = round(cdfwei(i_peak, parwei(lmr_inst)), digits = 4)
  prob_lp3_inst = round(cdfpe3(log_inst, parpe3(lpear_daily)), digits =4)
  
  # *****************************************************
  # Estimate Return Periods for each Distribution (using CDF Prob of Non-Exced)

  rp_gev_inst = round(1 / (1 - prob_gev_inst), digits = 2)
  rp_ln3_inst = round(1 / (1 - prob_ln3_inst), digits = 2)
  rp_glo_inst = round(1 / (1 - prob_glo_inst), digits = 2)
  rp_wak_inst = round(1 / (1 - prob_wak_inst), digits = 2)
  rp_gum_inst = round(1 / (1 - prob_gum_inst), digits = 2)
  rp_wei_inst = round(1 / (1 - prob_wei_inst), digits = 2)
  rp_lp3_inst = round(1 / (1 - prob_lp3_inst), digits = 2)
  
    
  
  plotlmrdia(lmrdia())
   
  print('Instantaneous Peaks')
  print ('### GEV ###')
  print(pargev(lmr_inst))
  print ('### LN3 ###')
  print(parln3(lmr_inst))
  print ('### PEAR-III ###')
  print(parpe3(lmr_inst))
  print ('### Wakeby ###')
  print(parwak(lmr_inst))
  print ('### Weibel ###')
  print(parwei(lmr_inst))
  print ('### Gumbel ###')
  print(pargum(lmr_inst))
  
  
    
  print('Daily Peaks')
  print ('### GEV ###')
  print(pargev(lmr_daily))
  print ('### LN3 ###')
  print(parln3(lmr_daily))
  print ('### PEAR-III ###')
  print(parpe3(lmr_daily))
  print ('### Wakeby ###')
  print(parwak(lmr_daily))
  print ('### Weibel ###')
  print(parwei(lmr_daily))
  print ('### Gumbel ###')
  print(pargum(lmr_daily))
  
  
  # print (src_data$PEAK)
  # # print(log_src)

  # no 3 param log-normal f_ln3_inst,
# out_instant <- data.frame(prob,ret_period,f_gev_inst,inst_lpeIII, f_glo_inst, f_wei_inst)
# out_daily <- data.frame(prob,ret_period,f_gev_daily,daily_lpeIII, f_glo_daily, f_wei_daily)
  
  
  # out_instant <- data.frame(prob,ret_period,f_gev_inst,f_ln3_inst,inst_lpeIII, f_glo_inst, f_wei_inst)
  # out_daily <- data.frame(prob,ret_period,f_gev_daily,f_ln3_daily,daily_lpeIII, f_glo_daily, f_wei_daily)

 out_instant <- data.frame(prob,ret_period,f_gev_inst,f_ln3_inst,inst_lpeIII,f_wak_inst, f_glo_inst, f_wei_inst, f_gum_inst)
 out_daily <- data.frame(prob,ret_period,f_gev_daily,f_ln3_daily,daily_lpeIII,f_wak_daily, f_glo_daily, f_wei_daily, f_gum_daily)

 out_cdf <- data.frame(i_year,i_peak, prob_gev_inst, prob_ln3_inst, prob_lp3_inst, prob_wak_inst, prob_glo_inst, prob_wei_inst, prob_gum_inst)
 out_rp <- data.frame(i_year,i_peak, rp_gev_inst, rp_ln3_inst, rp_lp3_inst, rp_wak_inst, rp_glo_inst, rp_wei_inst, rp_gum_inst)
 
 
  # out_instant <- data.frame(prob,ret_period,f_gev_inst,inst_lpeIII,f_wak_inst, f_glo_inst, f_wei_inst)
  # out_daily <- data.frame(prob,ret_period,f_gev_daily,f_ln3_daily,daily_lpeIII,f_wak_daily, f_glo_daily, f_wei_daily)
  
  # filename <- paste("C:/2121-Data/wsc/tmp/", name,"-freq.csv")
  # write.csv(output, filename)
  # createSheet(wb,name=shed_name)
  # writeWorksheet(wb,output,sheet=shed_name)
  # saveWorkbook(wb)
  
  txt_filename = paste("C:/2121-data/wsc/tmp/", stn,".txt", sep = "")
  graph_filename = paste("C:/2121-data/wsc/tmp/", stn,".pdf", sep = "")
  
  # print(txt_filename)
  # print(graph_filename)
  
  sink(txt_filename)
    print(stn)
    print(name)
    print(out_instant)
    print(out_daily)
    
    print(filled)
    
    print(out_rp)
    
    
    print(day_data)
    
    print('lmom.ub Instantaneous')
    print(lmr_inst)
    print('lmoms Instantaneous')
    print(list_lmoms_inst)
    
    print('lmom.ub Daily')
    print(lmr_daily)
    
    print('lmoms Daily')
    print(list_lmoms_daily)
    
    print('Instantaneous Peaks')
    print ('### GEV ###')
    print(pargev(lmr_inst))
    print ('### LN3 ###')
    print(parln3(lmr_inst))
    print ('### PEAR-III ###')
    print(pargev(lpear_inst))
    print ('### Wakeby ###')
    print(parwak(lmr_inst))
    print ('### Gen Logistic ###')
    print(parglo(lmr_inst))
    print ('### Weibel ###')
    print(parwei(lmr_inst))
    print ('### Gumbel ###')
    print(pargum(lmr_inst))

    print('Daily Peaks')
    print ('### GEV ###')
    print(pargev(lmr_daily))
    print ('### LN3 ###')
    print(parln3(lmr_daily))
    print ('### PEAR-III ###')
    print(pargev(lpear_daily))
    print ('### Wakeby ###')
    print(parwak(lmr_daily))
    print ('### Gen Logistic ###')
    print(parglo(lmr_daily))
    print ('### Weibel ###')
    print(parwei(lmr_daily))
    print ('### Gumbel ###')
    print(pargum(lmr_daily))


 graphics.off()

}
dbDisconnect(con)


# source("C:/DJ-2017/code/r-stats/freq_all.R")