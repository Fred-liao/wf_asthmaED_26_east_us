library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
library(fixest)
library(lubridate)

#Jiawen Liao, Cleveland Clinic
#v7, for publication review

rm(list = ls())

Asthma_ER = read_excel("~/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/Asthma_ER_v7.xlsx", 
                        sheet = "Asthma_ER_ADI_new", col_types = c( "date", "text", "numeric", "numeric", "numeric", 
                                                                "numeric","numeric","numeric","numeric","numeric","numeric"),skip = 1)

Asthma_ER = as.data.table(Asthma_ER)

setnames(Asthma_ER,old = c("Less than 25", "≥ 25 and < 50", "≥ 50 and < 75", "75 or more", "No value","Total" ), 
         new = c("ADI_0_25","ADI_25_50","ADI_50_75","ADI_75_100","No_ADI","Total Count"))
Asthma_ER[,Total_ADI := ADI_0_25+ADI_25_50+ADI_50_75+ADI_75_100]
#further to transpose to long-format
Asthma_ER_long = melt.data.table(Asthma_ER, id.var = c("Date","Exposure"), 
                                 measure.vars = c("ADI_0_25","ADI_25_50","ADI_50_75","ADI_75_100","No_ADI","Total Count"),
                                 variable.name = "ADI_stratify", value.name = "Count" )

Asthma_ER_long[,Exposure := factor(Exposure, levels = c("Low (PM2.5<5)","Moderate (5<PM2.5<50)", "High (PM2.5 > 50)", "Moderate_High (PM2.5 > 5)"   ))]
table(Asthma_ER_long$Exposure)

#read in weather data
#version 2 data (updated category) still named v1 in the server, but renamed in the local
weather = fread("/Users/liaoj4/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Data/HRRR_data_plot/pm25_category_daily_grid_climate_v2.csv")
#estimate the mod+high group, using grid-cell weighted average
mod_high_weather = weather[pm25_category %in% c("Medium (>5-50 ug/m3)", "High (>50 ug/m3)" ) ,
                           .(grid_cell_count = sum(grid_cell_count),
                              county_count = sum(county_count),
                              grid_average_hrrr_pm25 = weighted.mean(grid_average_hrrr_pm25,w = grid_cell_count),
                              grid_average_mean_temperature_c = weighted.mean(grid_average_mean_temperature_c, w = grid_cell_count),
                              grid_average_mean_relative_humidity_pct = weighted.mean(grid_average_mean_relative_humidity_pct,w = grid_cell_count)),
                           by = "date"]

mod_high_weather[,pm25_category := "mod_high"]

weather_sub = rbindlist(list(weather[,.(date,pm25_category, grid_cell_count, county_count,grid_average_hrrr_pm25,grid_average_mean_temperature_c,grid_average_mean_relative_humidity_pct)],
                             mod_high_weather),use.names = T)

weather_sub[, pm25_category := data.table::fcase(
      pm25_category == "Low (0-5 ug/m3)" ,       "Low (PM2.5<5)",
      pm25_category == "Medium (>5-50 ug/m3)",  "Moderate (5<PM2.5<50)",
      pm25_category == "High (>50 ug/m3)" ,      "High (PM2.5 > 50)",
      pm25_category == "mod_high",              "Moderate_High (PM2.5 > 5)",
      default = as.character(pm25_category)
)]

          

weather_sub[, pm25_category := factor(
      pm25_category,
      levels = c(
            "Low (PM2.5<5)",
            "Moderate (5<PM2.5<50)",
            "High (PM2.5 > 50)",
            "Moderate_High (PM2.5 > 5)"
      )
)]

weather_sub[,date := as.POSIXct.Date(date)]
#merge weather with asthma_ER_long
Asthma_ER_long = merge.data.table(Asthma_ER_long,weather_sub, by.x = c("Date","Exposure"),by.y = c("date","pm25_category"),all.x = T, all.y = F)



#read in base patient population as offset in the model
base_pat = read_excel("~/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/Asthma_ER_v7.xlsx", 
                                   sheet = "Base_Pateint_ADI_new",skip = 1)
base_pat = as.data.table(base_pat)
setnames(base_pat,old = c( "Less than 25","≥ 25 and < 50","≥ 50 and < 75","75 or more","No value" ,"Total" ), 
         new = c("ADI_0_25","ADI_25_50","ADI_50_75","ADI_75_100","No_ADI","Total Count"))
base_pat[,Total_ADI := ADI_0_25+ADI_25_50+ADI_50_75+ADI_75_100]

base_pat_long = melt.data.table(base_pat,id.vars = "Exposure",variable.name = "ADI_stratify", value.name = "Base_pat_N" )
base_pat_long[Exposure == "Moderate_High (PM2.5 > 5", Exposure := "Moderate_High (PM2.5 > 5)"]
base_pat_long[Exposure == "Moderate (5≤PM2.5<50)", Exposure := "Moderate (5<PM2.5<50)"]
base_pat_long[Exposure == "High (PM2.5 ≥ 50)", Exposure := "High (PM2.5 > 50)"]


base_pat_long[, Exposure := factor(
      Exposure,
      levels = c(
            "Low (PM2.5<5)",
            "Moderate (5<PM2.5<50)",
            "High (PM2.5 > 50)",
            "Moderate_High (PM2.5 > 5)"
      )
)]


Asthma_ER_long = merge.data.table(Asthma_ER_long,base_pat_long, by = c("Exposure","ADI_stratify"),all.x = T)


## Statistical analysis ####
table(Asthma_ER_long$Exposure)

model_data = copy(Asthma_ER_long[Date >= as.Date("2026-07-08")])

#with additional M+H levels
model_data[,Exposure := factor(Exposure, levels = c("Low (PM2.5<5)","Moderate (5<PM2.5<50)", "High (PM2.5 > 50)", 
                                                    "Moderate_High (PM2.5 > 5)"   ))]
model_data[, Date := as.Date(Date)]

#main analysis
model_data[, Exposure_period := fcase(
      Date >= as.Date("2026-07-08") & Date <= as.Date("2026-07-13"), "Outside",
      Date >= as.Date("2026-07-15") & Date <= as.Date("2026-07-20"), "During",
      Date >= as.Date("2026-07-22") & Date <= as.Date("2026-07-27"), "Outside",
      default = NA_character_
)]

#sensitivity analysis

# model_data[, Exposure_period := fcase(
#       Date >= as.Date("2026-07-01") & Date <= as.Date("2026-07-06"), "Outside",
#       Date >= as.Date("2026-07-15") & Date <= as.Date("2026-07-20"), "During",
#       Date >= as.Date("2026-07-29") & Date <= as.Date("2026-08-03"), "Outside",
#       default = NA_character_
# )]




model_data[, Exposure_period := factor(
      Exposure_period,
      levels = c("Outside", "During")
)]

table(model_data$ADI_stratify)
table(model_data$Exposure)


# Regression model ####
### All Count Three Exp ####

#model 1: all count, including missing ADI
poisson_model <- fepois(
      Count ~ Exposure_period * Exposure  + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct   | Date + Exposure,
      data = model_data[ADI_stratify == 'Total Count' & Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)") & !is.na(Exposure_period)],
      vcov = "hetero"
)

summary(poisson_model)
exp(coef(poisson_model))
exp(confint(poisson_model))

results_all_count = as.data.table(summary(poisson_model)$coeftable,keep.rownames = "variable")
results_all_count[,model := "all"]

#model 2: Total count of particiapnts with ADI
poisson_model_2 = fepois(
      Count ~ Exposure_period * Exposure + 
            offset(log(Base_pat_N))+grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct | Date + Exposure,
      data = model_data[ADI_stratify == 'Total Count' & Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)")  & !is.na(Exposure_period)],
      vcov = "hetero"
)

summary(poisson_model_2)
exp(coef(poisson_model_2))
exp(confint(poisson_model_2))

results_all_count_2 = as.data.table(summary(poisson_model_2)$coeftable,keep.rownames = "variable")
results_all_count_2[,model := "all_ADI"]

### All Count Two Exp ####
#model 1: all count, including missing ADI
poisson_model_1_1 = fepois(
      Count ~ Exposure_period * Exposure  + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct | Date + Exposure,
      data = model_data[ADI_stratify == 'Total Count' & Exposure %in% c("Low (PM2.5<5)", "Moderate_High (PM2.5 > 5)") & !is.na(Exposure_period)],
      vcov = "hetero"
)

summary(poisson_model_1_1)
exp(coef(poisson_model_1_1))
exp(confint(poisson_model_1_1))

results_all_count_1_1 = as.data.table(summary(poisson_model_1_1)$coeftable,keep.rownames = "variable")
results_all_count_1_1[,model := "all"]

#model 2: Total count of particiapnts with ADI
poisson_model_1_2 = fepois(
      Count ~ Exposure_period * Exposure + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct | Date + Exposure,
      data = model_data[ADI_stratify == 'Total Count' & Exposure %in% c("Low (PM2.5<5)", "Moderate_High (PM2.5 > 5)")  & !is.na(Exposure_period)],
      vcov = "hetero"
)

summary(poisson_model_1_2)
exp(coef(poisson_model_1_2))
exp(confint(poisson_model_1_2))

results_all_count_1_2 = as.data.table(summary(poisson_model_1_2)$coeftable,keep.rownames = "variable")
results_all_count_1_2[,model := "all_ADI"]



### ADI Separate Three Exp ####

#ADI > 75
poisson_model_ADI_75_100 = fepois(
      Count ~ Exposure_period * Exposure + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct | Date + Exposure,
      data = model_data[ADI_stratify == 'ADI_75_100' & Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)","High (PM2.5 > 50)")],
      vcov = "hetero"
)

summary(poisson_model_ADI_75_100)
exp(coef(poisson_model_ADI_75_100))
exp(confint(poisson_model_ADI_75_100))
results_ADI_75_100 = as.data.table(summary(poisson_model_ADI_75_100)$coeftable,keep.rownames = "variable")

results_ADI_75_100[,model := "ADI>75"]


#ADI : 50 - 75
poisson_model_ADI_50_75 = fepois(
      Count ~ Exposure_period * Exposure + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct| Date + Exposure,
      data = model_data[ADI_stratify == 'ADI_50_75' & Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)","High (PM2.5 > 50)")],
      vcov = "hetero"
)

summary(poisson_model_ADI_50_75)
exp(coef(poisson_model_ADI_50_75))
exp(confint(poisson_model_ADI_50_75))
results_ADI_50_75 = as.data.table(summary(poisson_model_ADI_50_75)$coeftable,keep.rownames = "variable")

results_ADI_50_75[,model := "50<ADI<75"]

#ADI : 25 - 50
poisson_model_ADI_25_50 = fepois(
      Count ~ Exposure_period * Exposure + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct | Date + Exposure,
      data = model_data[ADI_stratify == 'ADI_25_50' & Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)","High (PM2.5 > 50)")],
      vcov = "hetero"
)

summary(poisson_model_ADI_25_50)
exp(coef(poisson_model_ADI_25_50))
exp(confint(poisson_model_ADI_25_50))

results_ADI_25_50 = as.data.table(summary(poisson_model_ADI_25_50)$coeftable,keep.rownames = "variable")

results_ADI_25_50[,model := "25<ADI<50"]

#ADI : 0 - 25
poisson_model_ADI_0_25 = fepois(
      Count ~ Exposure_period * Exposure + 
            offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct | Date+ Exposure,
      data = model_data[ADI_stratify == 'ADI_0_25' & Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)","High (PM2.5 > 50)")],
      vcov = "hetero"
)

summary(poisson_model_ADI_0_25)
exp(coef(poisson_model_ADI_0_25))
exp(confint(poisson_model_ADI_0_25))

results_ADI_0_25 = as.data.table(summary(poisson_model_ADI_0_25)$coeftable,keep.rownames = "variable")

results_ADI_0_25[,model := "0<ADI<25"]

#no ADI
poisson_model_no_ADI <- fepois(
      Count ~ Exposure_period * Exposure 
      + offset(log(Base_pat_N)) +grid_average_mean_temperature_c +  grid_average_mean_relative_humidity_pct| Date+ Exposure,
      data = model_data[ADI_stratify == 'No_ADI'& Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)","High (PM2.5 > 50)")],
      vcov = "hetero"
)

summary(poisson_model_no_ADI)
results_poisson_model_no_ADI = as.data.table(summary(poisson_model_no_ADI)$coeftable,keep.rownames = "variable")
results_poisson_model_no_ADI[,model := "no_ADI"]
#merge - three levels, all count (including with and without ADI) and by ADI group
all_results = rbindlist(list(results_all_count,results_ADI_75_100,results_ADI_50_75,results_ADI_25_50,
                             results_ADI_0_25,results_poisson_model_no_ADI))
all_results = all_results[variable %in% c("Exposure_periodDuring:ExposureModerate (5<PM2.5<50)","Exposure_periodDuring:ExposureHigh (PM2.5 > 50)")]

all_results[,LCI := Estimate - 1.96*`Std. Error`]
all_results[,UCI := Estimate + 1.96*`Std. Error`]

all_results[,RR := exp(Estimate)]
all_results[,LCI_RR := exp(LCI)]
all_results[,UCI_RR := exp(UCI)]

all_results[,variable2 := factor(variable, 
                                levels = c("Exposure_periodDuring:ExposureModerate (5<PM2.5<50)","Exposure_periodDuring:ExposureHigh (PM2.5 > 50)"), 
                                labels = c("Moderate (5<PM2.5<50) vs Unexposed","High (PM2.5>50) vs Unexposed"))]
### Summary of Count ####
model_data2 = copy(model_data)

model_data2[, Exposure_period2 := fcase(
      Date >= as.Date("2026-07-08") & Date <= as.Date("2026-07-13"), "Before",
      Date >= as.Date("2026-07-15") & Date <= as.Date("2026-07-20"), "During",
      Date >= as.Date("2026-07-22") & Date <= as.Date("2026-07-27"), "After",
      default = NA_character_
)]

AR_count = model_data2[,.(Ave_count = round(mean(Count),digits = 0) ), by = c("Exposure","ADI_stratify","Exposure_period2") ]
AR_count = dcast.data.table(AR_count,Exposure + ADI_stratify ~ Exposure_period2, value.var = "Ave_count")


## Parellel assumption ####
outside_data = copy(model_data)[Exposure_period == "Outside"]
outside_data[, Exposure := factor(Exposure)]
outside_data[, Exposure := relevel(Exposure, ref = levels(Exposure)[1])]

outside_dates = sort(unique(outside_data$Date))

outside_data[, outside_t := match(Date, outside_dates)]

#parelell test
m_outside_trend = fepois(
      Count ~ outside_t * Exposure +
            offset(log(Base_pat_N)) +
            grid_average_mean_temperature_c +
            grid_average_mean_relative_humidity_pct,
      data = outside_data[ADI_stratify == 'Total Count' & 
                                Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)") & !is.na(Exposure_period)],
      vcov = "hetero"
)
#test
wald(m_outside_trend, keep = "outside_t:Exposure")
#not statistically different across groups

#by ADI
#ADV > 75
m_outside_trend = fepois(
      Count ~ outside_t * Exposure +
            offset(log(Base_pat_N)) +
            grid_average_mean_temperature_c +
            grid_average_mean_relative_humidity_pct,
      data = outside_data[ADI_stratify == 'ADI_75_100'& Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)")  & !is.na(Exposure_period)],
      vcov = "hetero"
)
#test
wald(m_outside_trend, keep = "outside_t:Exposure")

#ADI: 50 - 75
m_outside_trend = fepois(
      Count ~ outside_t * Exposure +
            offset(log(Base_pat_N)) +
            grid_average_mean_temperature_c +
            grid_average_mean_relative_humidity_pct,
      data = outside_data[ADI_stratify == 'ADI_50_75'& Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)")  & !is.na(Exposure_period)],
      vcov = "hetero"
)
#test
wald(m_outside_trend, keep = "outside_t:Exposure")

#ADI: 25- 50
m_outside_trend = fepois(
      Count ~ outside_t * Exposure +
            offset(log(Base_pat_N)) +
            grid_average_mean_temperature_c +
            grid_average_mean_relative_humidity_pct,
      data = outside_data[ADI_stratify == 'ADI_25_50'& Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)")  & !is.na(Exposure_period)],
      vcov = "hetero"
)
#test
wald(m_outside_trend, keep = "outside_t:Exposure")

#ADI: 0-25
m_outside_trend = fepois(
      Count ~ outside_t * Exposure +
            offset(log(Base_pat_N)) +
            grid_average_mean_temperature_c +
            grid_average_mean_relative_humidity_pct,
      data = outside_data[ADI_stratify == 'ADI_0_25'& Exposure %in% c("Low (PM2.5<5)", "Moderate (5<PM2.5<50)",  "High (PM2.5 > 50)")  & !is.na(Exposure_period)],
      vcov = "hetero"
)
#test
wald(m_outside_trend, keep = "outside_t:Exposure")


## Plot ####

plot_data = copy(all_results[,.(model,variable,RR,LCI_RR,UCI_RR,`Pr(>|z|)`)])

# Create concise exposure labels
plot_data[, exposure_group := fifelse(
      grepl("Moderate", variable),
      "Moderate (5 < PM2.5 < 50)",
      "High (PM2.5 > 50)"
)]

# Control the order of ADI strata and exposure groups 
# exclude no ADI here
plot_data2 = plot_data[model != "No ADI"]

plot_data2[, model := factor(
      model,
      levels = c( "0<ADI<25","25<ADI<50","50<ADI<75", "ADI>75", "all", "no_ADI"),
      labels = c ("ADI < 25","25 < ADI < 50","50 < ADI < 75", "ADI > 75",  "Overall", "No ADI")
)]

plot_data2[, exposure_group := factor(
      exposure_group,
      levels = c(
            "Moderate (5 < PM2.5 < 50)",
            "High (PM2.5 > 50)"
      )
)]

# Format estimates for optional text labels
plot_data2[, RR_label := sprintf(
      "%.2f (%.2f–%.2f)",
      RR, LCI_RR, UCI_RR
)]



#only one, using 10 as cut off
# source("/Users/liaoj4/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/plot_5_ADI.R")

#regular main analysis
source("/Users/liaoj4/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/plot_7_ADI.R")

#sensitivity analysis
source("/Users/liaoj4/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/plot_7_ADI_s1.R")



combined_plot_v2

ggsave(
      combined_plot_v2,
      filename = "/Users/liaoj4/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/Figure_ADI_int_p_v7.jpeg",
      width = 16*0.9,
      height = 9*0.85,
      dpi = 600
)

#sensitivity
ggsave(
      combined_plot_v2,
      filename = "/Users/liaoj4/Library/CloudStorage/OneDrive-ClevelandClinic/Research/HRRR_Smoke/Epic_Cosmos_results/Figure_ADI_int_p_v7_s.jpeg",
      width = 16*0.95,
      height = 9*0.85,
      dpi = 600
)








