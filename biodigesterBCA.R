### Private & Public Health Benefits of Biodigesters fed mixed feedstock of cattle manure and Ceratophyllum demersum ###
### Molly Doruska & Emily Selland ###
# Created: September, 2024
# Date last modified: July 20, 2026

# Clean up
rm(list=ls()) 

# library packages
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggpattern)

## read in household survey data
data<-read_xlsx("biodigester_householdsurvey_forsharing.xlsx",sheet="SurveyResults")

## exchange rate for days with trading: March 2023 (timing of household survey)
# 609.989 FCFA to 1 USD
### citation: LGSE Workspace (2026). US Dollar/West African CFA Franc BCEAO FX Spot Rate. Access March 20, 2026
### http://www.lseg.com/en/data-analytics/products/workspace

##### Private Benefits ####
# calculate products of biodigester each month (30 days)
## frequency of feeding the biodigester 
data$manure.monthly<-NA
data$manure.monthly[data$manure.weekly == "Once a day"] <- 30
data$manure.monthly[data$manure.weekly == "Twice a day"] <- 60
data$manure.monthly[data$manure.weekly == "Every other day"] <- 15
data$manure.monthly[data$manure.weekly == "1 fois/jour. sometimes 2 times/day"] <- 30
data$manure.monthly[data$manure.weekly == "1 tree days"] <- 10

# meals per 30 days 
data$meals.perday[data$meals.perday=="more than 3"]<-4
data$meals.perday<-as.numeric(data$meals.perday)
data$meals_per_month <- data$manure.monthly * data$meals.perday

## value of digestate fertilizer production
# fertilizer cycles (month measure)
data$fertilizer.produced<-as.numeric(data$fertilizer.produced)
data$fert_cycle <- 30 / data$fertilizer.produced

# tons of fertilizer per month 
data$fertilizer.amount<-as.numeric(data$fertilizer.amount)
data$fert_per_month <- data$fertilizer.amount*data$fert_cycle
print(mean(data$fert_per_month, na.rm = TRUE))

# fertilizer benefit per month, value in USD
data$fert_val <- data$fert_per_month*30000
# in USD
data$fert_val.usd <- data$fert_per_month*30000/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD 
avg_monthly_benefit_fert <- mean(data$fert_val, na.rm = TRUE)
print(avg_monthly_benefit_fert)

# gas benefits per month
# citation: 2020-2021 Saint Louis, Senegal price report, the value of gas is le Gaz Butane de 6 kg (3085) et le Gaz Butane de 2,7 kg (1455) 
# https://www.ansd.sn/sites/default/files/2024-01/SES-Saint-Louis_2020-2021.pdf
# https://www.ansd.sn/ses-regionales?field_year_value=All&field_regions_ses_target_id=8

p_gas_6 <- 3085 / 6 
p_gas_27 <- 1455 / 2.7 

# calculate gas produced per day and used per meal in experiment
gas_data<-read_xlsx("biodigester_householdsurvey_forsharing.xlsx",sheet="GasConsumption")

# mean, median gas per day, m^3, pilot study
avg_gas_per_day <- mean(gas_data$volume.day)
med_gas_per_day <- median(gas_data$volume.day)

# monthly gas output, pilot study
avg_gas_per_month_m3 <- avg_gas_per_day*30
med_gas_per_month_m3 <- med_gas_per_day*30

# mean, median gas per meal, pilot study
avg_gas_per_meal <- mean(gas_data$volumegas.meal)
med_gas_per_meal <- median(gas_data$volumegas.meal)

# calculate gas output in biodigester survey data 
data$avg_gas_month_m3 <- data$meals_per_month * avg_gas_per_meal 
data$med_gas_month_m3 <- data$meals_per_month * med_gas_per_meal 

print(mean(data$avg_gas_month_m3, na.rm = TRUE))
print(median(data$avg_gas_month_m3, na.rm = TRUE))

# compare the energy values of butane to biogas, using the median LHV (MJ/kg) from the pilot study
lhv_biogas<-15.4
density_biogas<-1.2 #kg/m^3, median value of biogas density typically considered. see Emetere, Chikwendu & Afolalu, 2022 - https://pmc.ncbi.nlm.nih.gov/articles/PMC9189137/
data$ave_biogas.kg<-data$avg_gas_month_m3*density_biogas
data$ave_biogas.energy<-data$ave_biogas.kg*lhv_biogas
data$ave_lpg.equiv.kg<-data$ave_biogas.energy/46.5 #LHV of butane, 46.5 MJ/kg following resource https://doi.org/10.1016/j.seta.2022.102508 
data$med_biogas.kg<-data$med_gas_month_m3*density_biogas
data$med_biogas.energy<-data$med_biogas.kg*lhv_biogas
data$med_lpg.equiv.kg<-data$med_biogas.energy/46.5 #kg

# value of gas per month 
data$avg_gas_val_27 <- data$ave_lpg.equiv.kg*p_gas_27
data$avg_gas_val_6 <- data$ave_lpg.equiv.kg*p_gas_6
data$med_gas_val_27 <- data$med_lpg.equiv.kg*p_gas_27
data$med_gas_val_6 <- data$med_lpg.equiv.kg*p_gas_6

avg_a_gas_val_27 <- mean(data$avg_gas_val_27, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD 
avg_a_gas_val_6 <- mean(data$avg_gas_val_6, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD 
avg_m_gas_val_27 <- mean(data$med_gas_val_27, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD 
avg_m_gas_val_6 <- mean(data$med_gas_val_6, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD 
# average benefits based on different ways of calculating gas output, value in USD
print(avg_a_gas_val_27)
print(avg_a_gas_val_6)
print(avg_m_gas_val_27)
print(avg_m_gas_val_6)

## Collection of biodigester inputs
# time collecting manure per month 
data$manure.hours<-as.numeric(data$manure.hours)
data$manure_hrs <- data$manure.hours*30 
print(mean(data$manure_hrs, na.rm = TRUE)) 

# time collecting water per month 
data$water_hrs <- as.numeric(data$waterhours)*30 

# total labor hours per month 
data$labor_hrs <- data$manure_hrs + data$water_hrs

# value of labor per month 
data$labor_cost_mh <- data$labor_hrs*(2000/4) #KU Leuven median wage rate
data$labor_cost_hh <- data$labor_hrs*(2092/4) #KU Leuven mean wage rate
data$labor_cost_ml <- data$labor_hrs*(1066/4) #BAME mean wage rate
data$labor_cost_ll <- data$labor_hrs*(1042/4) #BAME median wage rate

print(mean(data$labor_cost_hh, na.rm = TRUE))
print(mean(data$labor_cost_mh, na.rm = TRUE))
print(mean(data$labor_cost_ml, na.rm = TRUE))
print(mean(data$labor_cost_ll, na.rm = TRUE))

# add in fixed costs of carts 
data$cart_cost <- 30*2000

# add in depreciated cost of biodigester 
data$ten_m3 <- 883200 
data$twelve_m3 <- 1007238
data$ten_ten <- (data$ten_m3*0.1)/12 
data$ten_fifteen <- (data$ten_m3*0.0667)/12
data$twelve_ten <- (data$twelve_m3*0.1)/12 
data$twelve_fifteen <- (data$twelve_m3*0.0667)/12

print(mean(data$ten_ten))
print(mean(data$ten_fifteen))
print(mean(data$twelve_ten))
print(mean(data$twelve_fifteen))

### Manure only costs ###
# total costs 
data$total_cost_month_mh <- data$labor_cost_mh + data$cart_cost + data$ten_ten 
data$total_cost_month_hh <- data$labor_cost_hh + data$cart_cost + data$twelve_ten
data$total_cost_month_ml <- data$labor_cost_ml + data$cart_cost + data$twelve_fifteen
data$total_cost_month_ll <- data$labor_cost_ll + data$cart_cost + data$ten_fifteen 

# average total cost 
avg_monthly_cost_mh <- mean(data$total_cost_month_mh, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  
avg_monthly_cost_hh <- mean(data$total_cost_month_hh, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  
avg_monthly_cost_ml <- mean(data$total_cost_month_ml, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  
avg_monthly_cost_ll <- mean(data$total_cost_month_ll, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  

print(avg_monthly_cost_hh) #KU Leuven mean wage rate, 12m^3, 10 years
print(avg_monthly_cost_mh) #KU Leuven median wage rate, 10m^3, 10 years
print(avg_monthly_cost_ml) #BAME mean wage rate, 12m^3, 15 years
print(avg_monthly_cost_ll) #BAME median wage rate, 10m^3, 15 years

### Mixed feedstock costs - manure and Ceratophyllum demersum ###
# mixed feedstock evaluated here is the substitution treatment evaluated during the field study: 90L of manure and 36L of ceratophyllum demersum

# the costs of manure inputs for a mixed feedstock biodigester are 71.4% that of the control (126L of cattle manure) 
    # take the daily manure hours and split into 3 days mixed feeding and 4 days full manure feeding
data$manure_hrs_mixed<-((data$manure.hours*0.714)*3 +(data$manure.hours)*4)*4.285714 # to reach 30 average days in a month
    ##### This could change. do we want to assume the mixed feedstock is fed every day? assume it only replaces 3 days of manure-only feeding? or scale the manure-only from 30 days to only 3x a week to be aligned with this?  ##### 
median(data$manure_hrs_mixed,na.rm=TRUE) # saves 3.677 hours
data$labor_hrs_mixed <- data$manure_hrs_mixed + data$water_hrs
data$labor_cost_mh_mixed <- data$labor_hrs_mixed*(2000/4) #KU Leuven median wage rate
data$labor_cost_hh_mixed <- data$labor_hrs_mixed*(2092/4) #KU Leuven mean wage rate
data$labor_cost_ml_mixed <- data$labor_hrs_mixed*(1066/4) #BAME mean wage rate
data$labor_cost_ll_mixed <- data$labor_hrs_mixed*(1042/4) #BAME median wage rate

# add in the cost of vegetation removal - 
rohrdaily <- 647.916519271514 # daily average removal by people, 4 hours of labor, in Rohr et al. in kgs 
# 24 L measured at 4848 g
4848/24*36 #7272 g per 36L in volume
dailyreqg<-7272 #g of Ceratophyllum demersum fed to a household biodigester 3 times a week in this study (36L in volume), the highest tested

yearreqkg<-dailyreqg/1000*156 #assume 3x a week feeding (highest tested in our study), 156 days a year, and convert to kg for annual kg of Ceratophyllum removed for one biodigester

data$labor_veg<-yearreqkg/rohrdaily #relative labor hours
data$labor_veg_month<-data$labor_veg*4/12 #hours per month, 0.58
data$labor_cost_mh_veg <- data$labor_veg_month*(2000/4) #KU Leuven median wage rate
data$labor_cost_hh_veg <- data$labor_veg_month*(2092/4) #KU Leuven mean wage rate
data$labor_cost_ml_veg <- data$labor_veg_month*(1066/4) #BAME mean wage rate
data$labor_cost_ll_veg <- data$labor_veg_month*(1042/4) #BAME median wage rate

# value of labor per month 
data$labor_cost_mh_mixed2<-data$labor_cost_mh_mixed+data$labor_cost_mh_veg
data$labor_cost_hh_mixed2<-data$labor_cost_hh_mixed+data$labor_cost_hh_veg
data$labor_cost_ml_mixed2<-data$labor_cost_ml_mixed+data$labor_cost_ml_veg
data$labor_cost_ll_mixed2<-data$labor_cost_ll_mixed+data$labor_cost_ll_veg


# total costs 
# we assume that the cart costs would not change because of the need to transport harvested vegetation, which would replace the harvested manure
data$total_cost_month_mh_mixed <- data$labor_cost_mh_mixed2 + data$cart_cost + data$ten_ten 
data$total_cost_month_hh_mixed <- data$labor_cost_hh_mixed2 + data$cart_cost + data$twelve_ten
data$total_cost_month_ml_mixed <- data$labor_cost_ml_mixed2 + data$cart_cost + data$twelve_fifteen
data$total_cost_month_ll_mixed <- data$labor_cost_ll_mixed2 + data$cart_cost + data$ten_fifteen 
# average 
avg_monthly_cost_mh_mixed <- mean(data$total_cost_month_mh_mixed, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  
avg_monthly_cost_hh_mixed <- mean(data$total_cost_month_hh_mixed, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  
avg_monthly_cost_ml_mixed <- mean(data$total_cost_month_ml_mixed, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  
avg_monthly_cost_ll_mixed <- mean(data$total_cost_month_ll_mixed, na.rm = TRUE)/609.989 #conversion of FCFA to USD following exchange rate of 609.989 FCFA to 1 USD  

print(avg_monthly_cost_hh_mixed) #KU Leuven mean wage rate, 12m^3, 10 years
print(avg_monthly_cost_mh_mixed) #KU Leuven median wage rate, 10m^3, 10 years
print(avg_monthly_cost_ml_mixed) #BAME mean wage rate, 12m^3, 15 years
print(avg_monthly_cost_ll_mixed) #BAME median wage rate, 10m^3, 15 years


### Manure only Benefit Cost Ratio per month
cartcosts<-mean(data$cart_cost, na.rm = TRUE)
ten_ten<-mean(data$ten_ten)
ten_fifteen<-mean(data$ten_fifteen)
twelve_ten<-mean(data$twelve_ten)
twelve_fifteen<-mean(data$twelve_fifteen)
labor_cost_hh<-mean(data$labor_cost_hh, na.rm = TRUE)
labor_cost_mh<-mean(data$labor_cost_mh, na.rm = TRUE)
labor_cost_ml<-mean(data$labor_cost_ml, na.rm = TRUE)
labor_cost_ll<-mean(data$labor_cost_ll, na.rm = TRUE)


data_monthlyvalues_manure<-data.frame(cartcosts=c(cartcosts), #fcfa
                                      deprecitation=c(ten_ten,ten_fifteen,twelve_ten,twelve_fifteen), #fcfa
                                      laborcosts=c(labor_cost_hh,labor_cost_mh,labor_cost_ml,labor_cost_ll), #fcfa
                                      benefit.gas=c(avg_a_gas_val_27,avg_a_gas_val_6,avg_m_gas_val_27,avg_m_gas_val_6), #usd
                                      benefit.fert=c(avg_monthly_benefit_fert)) #fcfa
bcr.manure<-data_monthlyvalues_manure %>% 
  expand(cartcosts,deprecitation,laborcosts,benefit.gas,benefit.fert) %>% 
  mutate(cost.combinations=(cartcosts+laborcosts+deprecitation)/609.989, 
        ratio=(benefit.gas + benefit.fert/609.989) / cost.combinations)
print(bcr.manure)


### Mixed Feedstock Benefit Cost Ratio per month
labor_cost_hh_mixed<-mean(data$labor_cost_hh_mixed2, na.rm = TRUE)
labor_cost_mh_mixed<-mean(data$labor_cost_mh_mixed2, na.rm = TRUE)
labor_cost_ml_mixed<-mean(data$labor_cost_ml_mixed2, na.rm = TRUE)
labor_cost_ll_mixed<-mean(data$labor_cost_ll_mixed2, na.rm = TRUE)
data_monthlyvalues_mixed<-data.frame(cartcosts=c(cartcosts),
                                      deprecitation=c(ten_ten,ten_fifteen,twelve_ten,twelve_fifteen),
                                      laborcosts=c(labor_cost_hh_mixed,labor_cost_mh_mixed,labor_cost_ml_mixed,labor_cost_ll_mixed),
                                      benefit.gas=c(avg_a_gas_val_27,avg_a_gas_val_6,avg_m_gas_val_27,avg_m_gas_val_6),
                                      benefit.fert=c(avg_monthly_benefit_fert))
bcr.mixed<-data_monthlyvalues_mixed %>% 
  expand(cartcosts,deprecitation,laborcosts,benefit.gas,benefit.fert) %>% 
  mutate(cost.combinations=(cartcosts+laborcosts+deprecitation)/609.989,
         ratio=(benefit.gas + benefit.fert/609.989) / cost.combinations )
print(bcr.mixed)


##### Public Benefits ####
# parameters from Rohr et al. 2023 to scale public health benefits
deltaRI<-0.095 #change in S. mansoni prevalence
DW<-0.005 #disability weight of infection
POP<-824.68 #average village population
GNIpc<-1400 #per capita gross national income in USD
phb = -(deltaRI * DW * POP * GNIpc) 

#rohr et al was calculated based on total veg removed over the whole year
rohryearkg<-50642.125 #kg
rohryearg<-rohryearkg*1000 #g

# scale reduced infection to biodigester scenario
deltaRI.b1<-(deltaRI/rohryearkg)*yearreqkg #1 biodigester in village
deltaRI.b41<-(deltaRI/rohryearkg)*yearreqkg*41 #41 biodigesters in village, assuming 50% saturation of households in village of average size
deltaRI.b82<-(deltaRI/rohryearkg)*yearreqkg*82 #82 biodigesters in village, assuming 100% saturation of households in village of average size

#recalculate pub health benefit for biodigester scenarios
#1 biodigester
PHB.b1 = (deltaRI.b1 * DW * POP * GNIpc)
#41 biodigesters
PHB.b41 = (deltaRI.b41 * DW * POP * GNIpc)

# annual public health benefits to monthly
PHB.b1month<-PHB.b1/12
PHB.b41month<-PHB.b41/12

# recalculate the benefit-cost ratio for mixed feedstock biodigesters
### Mixed Feedstock Benefit Cost Ratio per month, public benefits included
data_monthlyvalues_mixed.public<-data.frame(cartcosts=c(cartcosts),
                                     deprecitation=c(ten_ten,ten_fifteen,twelve_ten,twelve_fifteen),
                                     laborcosts=c(labor_cost_hh_mixed,labor_cost_mh_mixed,labor_cost_ml_mixed,labor_cost_ll_mixed),
                                     benefit.gas=c(avg_a_gas_val_27,avg_a_gas_val_6,avg_m_gas_val_27,avg_m_gas_val_6),
                                     benefit.fert=c(avg_monthly_benefit_fert),
                                     public.benefit=c(PHB.b1month,PHB.b41month))
bcr.mixed.public<-data_monthlyvalues_mixed.public %>% 
  expand(cartcosts,deprecitation,laborcosts,benefit.gas,benefit.fert,public.benefit) %>% 
  mutate(cost.combinations=(cartcosts+laborcosts+deprecitation)/609.989,
         ratio=(benefit.gas + benefit.fert/609.989+public.benefit) / cost.combinations )
print(bcr.mixed.public)


#### Bootstrapping for Confidence Intervals ####
nreps <- 1000 # boostrap 1,000 reps permuting the decrease in manure time and reduction in infection
boot_result <- as.data.frame(matrix(ncol = 32, nrow = nreps))
colnames(boot_result) <- c("r1015bm6v1", "r1215bm6v1", "r1010km6v1", "r1210km6v1",
                           "r1015ba6v1", "r1215ba6v1", "r1010ka6v1", "r1210ka6v1",
                           "r1015bm2v1", "r1215bm2v1", "r1010km2v1", "r1210km2v1",
                           "r1015ba2v1", "r1215ba2v1", "r1010ka2v1", "r1210ka2v1",
                           "r1015bm6v2", "r1215bm6v2", "r1010km6v2", "r1210km6v2",
                           "r1015ba6v2", "r1215ba6v2", "r1010ka6v2", "r1210ka6v2",
                           "r1015bm2v2", "r1215bm2v2", "r1010km2v2", "r1210km2v2",
                           "r1015ba2v2", "r1215ba2v2", "r1010ka2v2", "r1210ka2v2")
for (i in 1:nreps) {
  set.seed(i)
  # random draw of reduction in manure 
  #use a standard deviation of 0.143 [(1-0.714)/2], and max the reduction at 1 (i.e., use of C. demersum would not cause an increase in manure labor)
  red<-max(0.5, min(1.0, rnorm(1, mean = 0.714, sd = 0.143))) 
  # random draw of reduction in infection rate 
  deltaRI<- rnorm(1, mean = 0.095, sd = 0.05) #change in S. mansoni prevalence
  
  ### Mixed feedstock costs - manure and Ceratophyllum demersum ###
  # mixed feedstock evaluated here is the substitution treatment evaluated during the field study: 90L of manure and 36L of ceratophyllum demersum
  # take the daily manure hours and split into 3 days mixed feeding and 4 days full manure feeding
  data$manure_hrs_mixed<-((data$manure.hours*red)*3 +(data$manure.hours)*4)*4.285714 # to reach 30 average days in a month
  data$labor_hrs_mixed <- data$manure_hrs_mixed + data$water_hrs
  data$labor_cost_hh_mixed <- data$labor_hrs_mixed*(2092/4) #KU Leuven mean wage rate
  data$labor_cost_ml_mixed <- data$labor_hrs_mixed*(1066/4) #BAME mean wage rate
  
  # add in the cost of vegetation removal - 
  data$labor_veg<-yearreqkg/rohrdaily #relative labor hours
  data$labor_veg_month<-data$labor_veg*4/12 #hours per month, 0.58
  data$labor_cost_hh_veg <- data$labor_veg_month*(2092/4) #KU Leuven mean wage rate
  data$labor_cost_ml_veg <- data$labor_veg_month*(1066/4) #BAME mean wage rate
  
  # value of labor per month 
  data$labor_cost_hh_mixed2<-data$labor_cost_hh_mixed+data$labor_cost_hh_veg
  data$labor_cost_ml_mixed2<-data$labor_cost_ml_mixed+data$labor_cost_ml_veg
  
  ### Mixed Feedstock Benefit Cost Ratio per month
  labor_cost_hh_mixed<-mean(data$labor_cost_hh_mixed2, na.rm = TRUE)
  labor_cost_ml_mixed<-mean(data$labor_cost_ml_mixed2, na.rm = TRUE)
  
  ##### Public Benefits 
  phb = -(deltaRI * DW * POP * GNIpc) #recalculate with variance
  
  # scale reduced infection to biodigester scenario
  deltaRI.b1<-(deltaRI/rohryearkg)*yearreqkg #1 biodigester in village
  deltaRI.b41<-(deltaRI/rohryearkg)*yearreqkg*41 #41 biodigesters in village, assuming 50% saturation of households in village of average size
  
  #recalculate pub health benefit for biodigester scenarios
  #1 biodigester
  PHB.b1 = (deltaRI.b1 * DW * POP * GNIpc)
  #41 biodigesters
  PHB.b41 = (deltaRI.b41 * DW * POP * GNIpc)
  
  # annual public health benefits to monthly
  PHB.b1month<-PHB.b1/12
  PHB.b41month<-PHB.b41/12
  
  # recalculate the benefit-cost ratio for mixed feedstock biodigesters
  ### Mixed Feedstock Benefit Cost Ratio per month, public benefits included
  data_monthlyvalues_mixed.public<-data.frame(cartcosts=c(cartcosts),
                                              deprecitation=c(ten_ten,ten_fifteen,twelve_ten,twelve_fifteen),
                                              laborcosts=c(labor_cost_hh_mixed,labor_cost_ml_mixed),
                                              benefit.gas=c(avg_a_gas_val_27,avg_a_gas_val_6,avg_m_gas_val_27,avg_m_gas_val_6),
                                              benefit.fert=c(avg_monthly_benefit_fert),
                                              public.benefit=c(PHB.b1month,PHB.b41month))
  bcr.mixed.public.boot<-data_monthlyvalues_mixed.public %>% 
    expand(cartcosts,deprecitation,laborcosts,benefit.gas,benefit.fert,public.benefit) %>% 
    mutate(cost.combinations=(cartcosts+laborcosts+deprecitation)/609.989,
           ratio=(benefit.gas + benefit.fert/609.989+public.benefit) / cost.combinations )
  
  # extract off key benefit cost ratios to save to get distribution 
  boot_result[i,1] <- bcr.mixed.public.boot[1, "ratio"]
  boot_result[i,2] <- bcr.mixed.public.boot[17, "ratio"]
  boot_result[i,3] <- bcr.mixed.public.boot[41, "ratio"]
  boot_result[i,4] <- bcr.mixed.public.boot[57, "ratio"]
  boot_result[i,5] <- bcr.mixed.public.boot[3, "ratio"]
  boot_result[i,6] <- bcr.mixed.public.boot[19, "ratio"]
  boot_result[i,7] <- bcr.mixed.public.boot[43, "ratio"]
  boot_result[i,8] <- bcr.mixed.public.boot[59, "ratio"]
  boot_result[i,9] <- bcr.mixed.public.boot[5, "ratio"]
  boot_result[i,10] <- bcr.mixed.public.boot[21, "ratio"]
  boot_result[i,11] <- bcr.mixed.public.boot[45, "ratio"]
  boot_result[i,12] <- bcr.mixed.public.boot[61, "ratio"]
  boot_result[i,13] <- bcr.mixed.public.boot[7, "ratio"]
  boot_result[i,14] <- bcr.mixed.public.boot[23, "ratio"]
  boot_result[i,15] <- bcr.mixed.public.boot[47, "ratio"]
  boot_result[i,16] <- bcr.mixed.public.boot[63, "ratio"]
  boot_result[i,17] <- bcr.mixed.public.boot[2, "ratio"]
  boot_result[i,18] <- bcr.mixed.public.boot[18, "ratio"]
  boot_result[i,19] <- bcr.mixed.public.boot[42, "ratio"]
  boot_result[i,20] <- bcr.mixed.public.boot[58, "ratio"]
  boot_result[i,21] <- bcr.mixed.public.boot[4, "ratio"]
  boot_result[i,22] <- bcr.mixed.public.boot[20, "ratio"]
  boot_result[i,23] <- bcr.mixed.public.boot[44, "ratio"]
  boot_result[i,24] <- bcr.mixed.public.boot[60, "ratio"]
  boot_result[i,25] <- bcr.mixed.public.boot[6, "ratio"]
  boot_result[i,26] <- bcr.mixed.public.boot[22, "ratio"]
  boot_result[i,27] <- bcr.mixed.public.boot[46, "ratio"]
  boot_result[i,28] <- bcr.mixed.public.boot[62, "ratio"]
  boot_result[i,29] <- bcr.mixed.public.boot[8, "ratio"]
  boot_result[i,30] <- bcr.mixed.public.boot[24, "ratio"]
  boot_result[i,31] <- bcr.mixed.public.boot[48, "ratio"]
  boot_result[i,32] <- bcr.mixed.public.boot[64, "ratio"]
}

# calculate 95% confidence interval 
# one household ratios 
quantile(boot_result$r1015bm6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215bm6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010km6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210km6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1015ba6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215ba6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010ka6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210ka6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1015bm2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215bm2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010km2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210km2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1015ba2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215ba2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010ka2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210ka2v1, probs = c(0.025, 0.975))

# half households ratio 
quantile(boot_result$r1015bm6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1215bm6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1010km6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1210km6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1015ba6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1215ba6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1010ka6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1210ka6v2, probs = c(0.025, 0.975))
quantile(boot_result$r1015bm2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1215bm2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1010km2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1210km2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1015ba2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1215ba2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1010ka2v2, probs = c(0.025, 0.975))
quantile(boot_result$r1210ka2v2, probs = c(0.025, 0.975))

# Bootstrap for private benefits only
for (i in 1:nreps) {
  set.seed(i)
  # random draw of reduction in manure 
  red<-max(0.5, min(1.0, rnorm(1, mean = 0.714, sd = 0.143))) 
  # random draw of reduction in infection rate 
  deltaRI<- rnorm(1, mean = 0.095, sd = 0.05) #change in S. mansoni prevalence
  
  ### Mixed feedstock costs - manure and Ceratophyllum demersum ###
  # mixed feedstock evaluated here is the substitution treatment evaluated during the field study: 90L of manure and 36L of ceratophyllum demersum
  # take the daily manure hours and split into 3 days mixed feeding and 4 days full manure feeding
  data$manure_hrs_mixed<-((data$manure.hours*red)*3 +(data$manure.hours)*4)*4.285714 # to reach 30 average days in a month
  data$labor_hrs_mixed <- data$manure_hrs_mixed + data$water_hrs
  data$labor_cost_hh_mixed <- data$labor_hrs_mixed*(2092/4) #KU Leuven mean wage rate
  data$labor_cost_ml_mixed <- data$labor_hrs_mixed*(1066/4) #BAME mean wage rate
  
  # add in the cost of vegetation removal - 
  data$labor_veg<-yearreqkg/rohrdaily #relative labor hours
  data$labor_veg_month<-data$labor_veg*4/12 #hours per month, 0.58
  data$labor_cost_hh_veg <- data$labor_veg_month*(2092/4) #KU Leuven mean wage rate
  data$labor_cost_ml_veg <- data$labor_veg_month*(1066/4) #BAME mean wage rate
  
  # value of labor per month 
  data$labor_cost_hh_mixed2<-data$labor_cost_hh_mixed+data$labor_cost_hh_veg
  data$labor_cost_ml_mixed2<-data$labor_cost_ml_mixed+data$labor_cost_ml_veg
  
  ### Mixed Feedstock Benefit Cost Ratio per month
  labor_cost_hh_mixed<-mean(data$labor_cost_hh_mixed2, na.rm = TRUE)
  labor_cost_ml_mixed<-mean(data$labor_cost_ml_mixed2, na.rm = TRUE)
  ##### Public Benefits 
  phb = -(deltaRI * DW * POP * GNIpc) #recalculate with variance
  # scale reduced infection to biodigester scenario
  deltaRI.b1<-(deltaRI/rohryearkg)*yearreqkg #1 biodigester in village
  deltaRI.b41<-(deltaRI/rohryearkg)*yearreqkg*41 #41 biodigesters in village, assuming 50% saturation of households in village of average size
  #recalculate pub health benefit for biodigester scenarios
  PHB.b1 = (deltaRI.b1 * DW * POP * GNIpc)
  PHB.b41 = (deltaRI.b41 * DW * POP * GNIpc)
  # annual public health benefits to monthly
  PHB.b1month<-PHB.b1/12
  PHB.b41month<-PHB.b41/12
  # recalculate the benefit-cost ratio for mixed feedstock biodigesters
  ### Mixed Feedstock Benefit Cost Ratio per month, public benefits included
  data_monthlyvalues_mixed.private<-data.frame(cartcosts=c(cartcosts),
                                              deprecitation=c(ten_ten,ten_fifteen,twelve_ten,twelve_fifteen),
                                              laborcosts=c(labor_cost_hh_mixed,labor_cost_ml_mixed),
                                              benefit.gas=c(avg_a_gas_val_27,avg_a_gas_val_6,avg_m_gas_val_27,avg_m_gas_val_6),
                                              benefit.fert=c(avg_monthly_benefit_fert),
                                              public.benefit=c(PHB.b1month,PHB.b41month))
  bcr.mixed.private.boot<-data_monthlyvalues_mixed.private %>% 
    expand(cartcosts,deprecitation,laborcosts,benefit.gas,benefit.fert,public.benefit) %>% 
    mutate(cost.combinations=(cartcosts+laborcosts+deprecitation)/609.989,
           ratio=(benefit.gas + benefit.fert/609.989) / cost.combinations )
  
  # extract off key benefit cost ratios to save to get distribution 
  boot_result[i,1] <- bcr.mixed.private.boot[1, "ratio"]
  boot_result[i,2] <- bcr.mixed.private.boot[17, "ratio"]
  boot_result[i,3] <- bcr.mixed.private.boot[41, "ratio"]
  boot_result[i,4] <- bcr.mixed.private.boot[57, "ratio"]
  boot_result[i,5] <- bcr.mixed.private.boot[3, "ratio"]
  boot_result[i,6] <- bcr.mixed.private.boot[19, "ratio"]
  boot_result[i,7] <- bcr.mixed.private.boot[43, "ratio"]
  boot_result[i,8] <- bcr.mixed.private.boot[59, "ratio"]
  boot_result[i,9] <- bcr.mixed.private.boot[5, "ratio"]
  boot_result[i,10] <- bcr.mixed.private.boot[21, "ratio"]
  boot_result[i,11] <- bcr.mixed.private.boot[45, "ratio"]
  boot_result[i,12] <- bcr.mixed.private.boot[61, "ratio"]
  boot_result[i,13] <- bcr.mixed.private.boot[7, "ratio"]
  boot_result[i,14] <- bcr.mixed.private.boot[23, "ratio"]
  boot_result[i,15] <- bcr.mixed.private.boot[47, "ratio"]
  boot_result[i,16] <- bcr.mixed.private.boot[63, "ratio"]
  boot_result[i,17] <- bcr.mixed.private.boot[2, "ratio"]
  boot_result[i,18] <- bcr.mixed.private.boot[18, "ratio"]
  boot_result[i,19] <- bcr.mixed.private.boot[42, "ratio"]
  boot_result[i,20] <- bcr.mixed.private.boot[58, "ratio"]
  boot_result[i,21] <- bcr.mixed.private.boot[4, "ratio"]
  boot_result[i,22] <- bcr.mixed.private.boot[20, "ratio"]
  boot_result[i,23] <- bcr.mixed.private.boot[44, "ratio"]
  boot_result[i,24] <- bcr.mixed.private.boot[60, "ratio"]
  boot_result[i,25] <- bcr.mixed.private.boot[6, "ratio"]
  boot_result[i,26] <- bcr.mixed.private.boot[22, "ratio"]
  boot_result[i,27] <- bcr.mixed.private.boot[46, "ratio"]
  boot_result[i,28] <- bcr.mixed.private.boot[62, "ratio"]
  boot_result[i,29] <- bcr.mixed.private.boot[8, "ratio"]
  boot_result[i,30] <- bcr.mixed.private.boot[24, "ratio"]
  boot_result[i,31] <- bcr.mixed.private.boot[48, "ratio"]
  boot_result[i,32] <- bcr.mixed.private.boot[64, "ratio"]
}

# calculate 95% confidence interval 
quantile(boot_result$r1015bm6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215bm6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010km6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210km6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1015ba6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215ba6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010ka6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210ka6v1, probs = c(0.025, 0.975))
quantile(boot_result$r1015bm2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215bm2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010km2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210km2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1015ba2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1215ba2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1010ka2v1, probs = c(0.025, 0.975))
quantile(boot_result$r1210ka2v1, probs = c(0.025, 0.975))


#### Compare lifespan costs to buying synthetic fertilizer and LPG ####
## buying liquid petroleum and synthetic fertilizer
lifespans_yrs <- c(10, 15)
# investment costs (FCFA)
investcost_10m3 <- mean(data$ten_m3,na.rm=TRUE)
investcost_12m3 <- mean(data$twelve_m3,na.rm=TRUE)

# Monthly Operating (FCFA), take the average across labor for biodigesters for simplification
avg_labor_fcfa <- mean(c(labor_cost_hh, labor_cost_mh, labor_cost_ml, labor_cost_ll), na.rm = TRUE)
avg_cart_fcfa <- mean(data$cart_cost,na.rm=TRUE) # annual cart cost
avg_labor_fcfa_mix <- mean(c(labor_cost_hh_mixed, labor_cost_mh_mixed, labor_cost_ml_mixed, labor_cost_ll_mixed), na.rm = TRUE)

# Monthly Benefits (Avoided Costs in USD), again take the average across labor for biodigesters for simplification
avg_gas_benefit_usd <- mean(c(avg_a_gas_val_27, avg_a_gas_val_6, avg_m_gas_val_27, avg_m_gas_val_6),na.rm=TRUE)

# Approximated monthly fertilizer expenditure in the region
97790.52/4*12 #FCFA, for 4 months of year so calculate to year, baseline DISES
    #median = 27125 FCFA
84478.25/4*12 #FCFA, for 4 months of year so calculate to year, midline DISES
    #median = 54000 FCFA
monthlyfert_fcfa<-((97790.52/4)+(84478.25/4))/2
### to confirm whether this makes sense, we can compare to survey data of annual expenditures of fertilizer separated into types, for which we only have price for urea
 
# define rest of values
fertpermonth_usd<-monthlyfert_fcfa/609.9 #usd
replacement_levels <- c(0.2, 0.5, 0.7) # From literature 

subsidy_scenarios <- data.frame( #Biodigester subsidy from government programs
  Subsidy_Label = c("Full Credit-Repayment", "Full Digester Subsidy", "Half Digester Subsidy"),
  Invest_Multiplier = c(1.0, 0.0, 0.5)
)

fert_price_scenarios <- data.frame( #synthetic fertilizer subsidy from government programs
  Fert_Price_Label = c("Subsidized Fertilizer", "34% Fertilizer Mark up", "50% Fertilizer Mark up"),
  Fert_Multiplier = c(1.0, 1.34, 1.50)
)

opex_scenarios <- data.frame(
  Feed_Type = c("Manure Only", "Mixed"),
  Labor_Cost_FCFA = c(avg_labor_fcfa, avg_labor_fcfa_mix),
  stringsAsFactors = FALSE
)

# all combinations
scenario_grid <- expand.grid(
  Lifespan_Yrs = lifespans_yrs, 
  Size = c("10m3", "12m3"),
  Replacement_Level = replacement_levels,
  Subsidy_Label = subsidy_scenarios$Subsidy_Label,
  Fert_Price_Label = fert_price_scenarios$Fert_Price_Label,
  Feed_Type = opex_scenarios$Feed_Type,                     
  stringsAsFactors = FALSE
) %>%
  left_join(subsidy_scenarios, by = "Subsidy_Label") %>%
  left_join(fert_price_scenarios, by = "Fert_Price_Label") %>%
  left_join(opex_scenarios, by = "Feed_Type")

# run across all combinations
all_outcomes <- scenario_grid %>%
  mutate(
    Months = Lifespan_Yrs * 12,
    
    # Initial Investments
    Initial_invest_USD = ifelse(Size == "10m3", investcost_10m3, investcost_12m3) / 609.9,
    Applied_Invest_USD = Initial_invest_USD * Invest_Multiplier,
    
    Lifetime_Opex_USD = (Labor_Cost_FCFA + avg_cart_fcfa / 12) / 609.9 * Months, #labor is on monthly basis already
    
    # Fertilizer Calculations 
    Adjusted_Fert_PerMonth_USD = fertpermonth_usd * Fert_Multiplier, #we assume all the fertilizer is bought at given subsidy level
    Lifetime_Fert_Purchase = Adjusted_Fert_PerMonth_USD * Months,
    
    # Residual fertilizer is what you STILL have to buy after replacing a % with digestate
    Residual_fert = Lifetime_Fert_Purchase * (1 - Replacement_Level), 
    
    # Totals
    Total_Biodigester_Cost = Applied_Invest_USD + Residual_fert + Lifetime_Opex_USD,
    Lifetime_Gas_Purchase = avg_gas_benefit_usd * Months, # this considers that a lower volume of LPG is needed compared to biogas due to higher energy level of LPG 
    Total_Purchase_Cost = Lifetime_Gas_Purchase + Lifetime_Fert_Purchase,
    
    # Final numbers
    Net_Savings_usd = Total_Purchase_Cost - Total_Biodigester_Cost,
    ROI_Percent = ifelse(Applied_Invest_USD > 0, (Net_Savings_usd / Applied_Invest_USD) * 100, NA) #will be NA for the full digester subsidy scenario
  )

print(all_outcomes %>% 
        dplyr::select(Lifespan_Yrs, Size, Replacement_Level, Subsidy_Label, Feed_Type, Fert_Price_Label, Net_Savings_usd, ROI_Percent))
plot_data <- all_outcomes %>% 
  filter(Lifespan_Yrs == 15) %>% 
  mutate(
    Fert_Price_Label = factor(Fert_Price_Label, 
                              levels = c("50% Fertilizer Mark up", 
                                         "34% Fertilizer Mark up", 
                                         "Subsidized Fertilizer")),
    Digester_Spec = paste(Size, "-", Feed_Type)
  ) %>% 
  mutate(
    Subsidy_Label = factor(Subsidy_Label, 
                              levels = c("Full Credit-Repayment", 
                                         "Half Digester Subsidy", 
                                         "Full Digester Subsidy"))
  )


ggplot(plot_data, aes(x = factor(Replacement_Level), y = Net_Savings_usd, 
                      fill = Size, pattern = Feed_Type)) + 
  geom_col_pattern(
    position = position_dodge(width = 0.85), 
    width = 0.75, 
    color = "black",           
    pattern_color = "black",     
    pattern_fill = "white",      
    pattern_angle = 45,          
    pattern_density = 0.15,       
    pattern_spacing = 0.04,
    pattern_key_scale_factor = 0.4
  ) +
  facet_grid(Fert_Price_Label ~ Subsidy_Label, scales = "free_y") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", alpha = 0.8) +
  
  scale_y_continuous() +
  scale_x_discrete(labels = c("0.2" = "20%", "0.5" = "50%", "0.7" = "70%")) +
  scale_fill_manual(values = c("10m3" = "#0072B2", "12m3" = "#009E73")) + 
  scale_pattern_manual(values = c("Mixed" = "none", "Manure Only" = "stripe")) +
  guides(
    fill = guide_legend(override.aes = list(pattern = "none")) ,
    pattern = guide_legend(override.aes = list(fill = "white", pattern_fill = "white")) 
  ) +

  labs(
    x = "Synthetic Fertilizer Replacement Level",
    y = "Net Lifetime Savings (USD)",
    fill = "Digester Size",
    pattern = "Biodigester Feed"
  ) +
  theme_bw() + 
  theme(
    strip.background = element_rect(fill = "#f7f7f7", color = NA),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.box = "horizontal"
  )

