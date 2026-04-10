library(tidyverse)
library(WDI)
library(vdemdata)
library(mgcv)
library(gratia)

data <- readRDS("data_df.rds")
spatial_data <- readRDS("spatial_data.rds")

############
####calculate the delay

data_delay <- data %>%
  group_by(id) %>%
  slice_min(order_by = timestamp_date, with_ties = T) %>% ##first time event was uploaded
  slice_min(order_by = date_id) %>% ##time of first appearance in our download
  ungroup()%>%
  filter(date_id != min(date_id)) %>% ##take the newly appeared events
  mutate(d = as.numeric(difftime(timestamp_date, event_date, units = "days"))) %>%
  mutate(delays = ifelse(d %% 7 == 0, d/7, floor(d/7)+1)) 

####data for covariates

# Indicator: GDP per capita (current US$)
indicator <- "NY.GDP.PCAP.CD"

# Get data from 2000 to 2024 for Africa
gdp_data <- WDI(
  indicator = indicator, 
  start = 2000, 
  end = 2024,
  extra = TRUE
)

gdp_data_clean <- gdp_data[!is.na(gdp_data[[indicator]]), ]

gdp_latest <- gdp_data_clean %>%
  group_by(country) %>%
  filter(year == max(year)) %>%
  ungroup() %>%
  select(country, year, GDP_per_capita = !!indicator)

#Indicator: Population in largest urban city
indicator2 <- "SP.URB.TOTL.IN.ZS"

pop_data <- WDI(
  indicator = indicator2, 
  start = 2000, 
  end = 2024,
  extra = TRUE
)

pop_data_clean <- pop_data[!is.na(pop_data[[indicator2]]),]

pop_latest <- pop_data_clean %>%
  group_by(country) %>%
  filter(year == max(year)) %>%
  ungroup() %>%
  select(country, year, pop_urban = !!indicator2)

#Indicator: Democracy

dem_data <- vdem %>%
  select(year, country_name, v2x_libdem, v2x_regime, v2mecenefm, v2mecenefi, v2meslfcen, v2mecenefibin) %>%
  group_by(country_name) %>%
  filter(year == max(year))


###Compile covariate


country_in_data <- data.frame(country = unique(data_delay$country))
country_out_data_WB <- data.frame(country = unique(gdp_latest$country), country_WB=unique(gdp_latest$country))

country_reference <- left_join(country_in_data, country_out_data_WB, by = "country") 

country_reference <- country_reference %>%
  mutate(
    country_WB = case_when(
      country == "Ivory Coast" ~ "Cote d'Ivoire",
      country == "Republic of Congo" ~ "Congo, Rep.",
      country == "Cape Verde" ~ "Cabo Verde",
      country == "Democratic Republic of Congo" ~ "Congo, Dem. Rep.",
      country == "Egypt" ~ "Egypt, Arab Rep.",
      country == "Gambia" ~ "Gambia, The",
      country == "eSwatini" ~ "Eswatini",
      country == "Somalia" ~ "Somalia, Fed. Rep.",
      TRUE ~ country_WB
    ),
    country_vdem = case_when(
      country ==  "Republic of Congo" ~ "Republic of the Congo",
      country == "Gambia" ~ "The Gambia",
      country == "Democratic Republic of Congo" ~ "Democratic Republic of the Congo",
      country == "eSwatini" ~ "Eswatini",
      TRUE ~ country
    )
  ) 


##add capital info

capital <- gdp_data %>%
  select(country, capital, longitude, latitude) %>%
  rename(long_cap = longitude, lat_cap = latitude) %>%
  mutate(across(c(long_cap, lat_cap), as.numeric)) %>%
  distinct()

country_reference <- country_reference %>%
  left_join(capital, by = c("country_WB" = "country")) 


#covariate

covariate_data <- country_reference %>%
  left_join(gdp_latest, by = c("country_WB" = "country")) %>%
  left_join(pop_latest,  by = c("country_WB" = "country")) %>%
  left_join(dem_data, by = c("country_vdem" = "country_name")) 

covariate_data_final <- covariate_data %>%
  select(country, GDP_per_capita, v2x_libdem, v2x_regime, pop_urban, v2mecenefm, v2mecenefi, v2meslfcen, v2mecenefibin)

###events 2023

data_2023 <- data %>%
  filter(date_id == max(date_id), year == 2023) 

data_2023_country <- data_2023 %>%
  group_by(country) %>%
  summarise(count_2023 = n())

#######with data 2023

covariate_data_final <- covariate_data_final %>%
  left_join(data_2023_country, by = "country")


###COMPILE EVERYTHING



####INFO ABOUT SOURCE AND COUNTRY >20


# data_delay_adjusted$d <- ifelse(data_delay_adjusted$delays >20, 20, data_delay_adjusted$delays)

# data_20_remove <- data_delay %>%
#   filter(timestamp_date == "2025-05-12"
#          & country == "Democratic Republic of Congo" &
#            source == "Forum de Paix de Beni"|
#            timestamp_date == "2025-01-28"
#          & country == "South Sudan" &
#            source == "Risk and Strategic Management, Corporation"|
#            timestamp_date == "2025-02-04"
#          & country == "Somalia" &
#            source == "Undisclosed Source" |
#            timestamp_date == "2024-09-23"
#          & country == "Somalia" &
#            source == "Undisclosed Source" |
#            timestamp_date == "2024-09-24"
#          & country == "Somalia" &
#            source == "Undisclosed Source" )
# 
# 
# data_delay_adjusted <- setdiff(data_delay_adjusted, data_20_remove)


data_20_remove <- data_delay %>%
  filter(timestamp_date == "2025-05-12"
         & country == "Democratic Republic of Congo" &
           source == "Forum de Paix de Beni"|
           timestamp_date == "2025-01-28"
         & country == "South Sudan" &
           source == "Risk and Strategic Management, Corporation"|
           timestamp_date == "2025-02-04"
         & country == "Somalia" &
           source == "Undisclosed Source" |
           timestamp_date == "2024-09-23"
         & country == "Somalia" &
           source == "Undisclosed Source" |
           timestamp_date == "2024-09-24"
         & country == "Somalia" &
           source == "Undisclosed Source" ) %>%
  select(id) %>%
  mutate(historical = "yes")

data_delay_adjusted <- data_delay %>%
  left_join(data_20_remove, by = "id") %>%
  mutate(historical = ifelse(is.na(historical), "no", "yes"))

data_delay_adjusted <- data_delay_adjusted %>%
  filter(!(country %in% c(
    "British Indian Ocean Territory",
    "Eritrea",
    "Mayotte",
    "Reunion",
    "Seychelles",
    "Sao Tome and Principe",
    "Equatorial Guinea"
  )))

data_final <- data_delay_adjusted %>%
  left_join(covariate_data_final, by = "country") %>%
  left_join(spatial_data, by = c("longitude", "latitude")) %>%
  drop_na() %>%
  mutate(
    fatality =
      case_when(
        fatalities == 0 ~ "No fat",
        fatalities >0 & fatalities <= 10 ~ "(0-10]",
        fatalities >10 & fatalities <= 50 ~ "(10-50]",
        fatalities>50 ~ ">50"
      )
  ) 
##############
###Cleaning 
data_final <- data_final %>%
  mutate(day = weekdays(event_date), fat_cum = fat_cum)

data_final$event_week <- floor_date(data_final$event_date, unit = "week", week_start = 1)
data_final <- data_final %>%
  group_by(country, event_week) %>%
  mutate(count_week = n(), fat_cum_week = sum(fatalities)) %>%
  ungroup()%>%
  group_by(country, event_type) %>%
  mutate(number_type = n())

fat_cum <- c()
for(i in 1:nrow(data_final)) {
  print(i)
  event_date_one <- data_final$event_date[i]
  sub_even_type_one <- data_final$sub_event_type[i]
  
  df_tem <- data_final %>%
    filter(event_date < event_date_one, event_date > "2024-01-01", sub_event_type == sub_even_type_one)
  fat_cum[i] <- ifelse(even_type_one > "2024-01-01", sum(df_tem$fatalities), data_final$fatalities[i])
} 




data_final <- readRDS("data_final.rds")



### DISTANCE 

dist_99th <- quantile(data_final$distance_capital , 0.99, na.rm = TRUE)
data_final$distance_capital <- ifelse(data_final$distance_capital > dist_99th, dist_99th, data_final$distance_capital)

# Calculate 5th percentile
pop_5th <- quantile(data_final$pop_50km_rad, 0.01, na.rm = TRUE)

data_final$pop_50km_rad <- ifelse(data_final$pop_50km_rad<pop_5th, pop_5th, data_final$pop_50km_rad)

###Data for oher covariates

gdp_5th <- quantile(covariate_data_final$GDP_per_capita, 0.05, na.rm = TRUE)
data_final$GDP_per_capita <- ifelse(data_final$GDP_per_capita < gdp_5th, gdp_5th, data_final$GDP_per_capita)

gdp_99th <- quantile(covariate_data_final$GDP_per_capita, 0.95, na.rm = TRUE)
data_final$GDP_per_capita <- ifelse(data_final$GDP_per_capita > gdp_99th, gdp_99th, data_final$GDP_per_capita)



surv_baseline <- function(data){
  raw_data_20 <- data %>%
    filter(delays > 20) %>%
    mutate(delays = 20)
  
  data <- data %>%
    filter(delays<=20)
  
  raw_data <- data %>% # data with delay
    rowwise() %>%
    do(data.frame(
      id = .$id,
      delays = 1:.$delays,
      # country = .$country, 
      # event_date = .$event_date, 
      # longitude = .$longitude, 
      # latitude = .$latitude, 
      # event_type = .$event_type, 
      # fatality = .$fatality, 
      # GDP_per_capita = .$GDP_per_capita,
      # v2x_regime = .$v2x_regime,
      # v2x_libdem = .$v2x_libdem,
      # day = .$day,
      # pop_50km_rad = .$pop_50km_rad,
      # dist = .$dist,
      # dist_bord = .$dist_bord,
      # count_2023 = .$count_2023,
      # pop_urban = .$pop_urban,
      # historical = .$historical,
      # fat_cum = .$fat_cum,
      # count_week = .$count_week,
      # fat_cum_week = .$fat_cum_week,
      # v2mecenefm = .$v2mecenefm,
      # v2mecenefi = .$v2mecenefi,
      # v2meslfcen = .$v2meslfcen,
      event = c(rep(0, .$delays -1), 1) 
    ))
  
  raw_data_20 <- raw_data_20 %>% # data with delay
    rowwise() %>%
    do(data.frame(
      id = .$id,
      delays = 1:.$delays,
      # country = .$country, 
      # event_date = .$event_date, 
      # longitude = .$longitude, 
      # latitude = .$latitude, 
      # event_type = .$event_type, 
      # fatality = .$fatality, 
      # GDP_per_capita = .$GDP_per_capita,
      # v2x_regime = .$v2x_regime,
      # v2x_libdem = .$v2x_libdem,
      # day = .$day,
      # pop_50km_rad = .$pop_50km_rad,
      # dist = .$dist,
      # dist_bord = .$dist_bord,
      # count_2023 = .$count_2023,
      # pop_urban = .$pop_urban,
      # historical = .$historical,
      # fat_cum = .$fat_cum,
      # count_week = .$count_week,
      # fat_cum_week = .$fat_cum_week,
      # v2mecenefm = .$v2mecenefm,
      # v2mecenefi = .$v2mecenefi,
      # v2meslfcen = .$v2meslfcen,
      event = rep(0, .$delays)
    ))
  
  raw_data <- rbind(raw_data, raw_data_20) %>%
    ungroup()
  return(raw_data)
}

data_clog <- surv_baseline(data_final)


data_clog <- data_clog %>%
  left_join(data_final[,!(names(data_final) == "delays")], by = "id") %>%
  mutate(
    log_pop = log(1+pop_50km_rad),
    log_gdp = log(GDP_per_capita),
    log_distance = log(1+dist),
    log_border = log(1+dist_bord),
    log_count = log(count_2023),
    log_fat = log(1+fat_cum_week),
    log_count_week = log(1+count_week),
    internet = ifelse(v2mecenefibin<0, "no", "yes")
  )  

data_clog$country <- as.factor(data_clog$country)
data_clog$event_type <- factor(data_clog$event_type)
data_clog$day <- as.factor(data_clog$day)
data_clog$day <- relevel(data_clog$day, ref = "Monday")
data_clog$fatality <- as.factor(data_clog$fatality)
data_clog$fatality <- relevel(data_clog$fatality , ref = "No fat")


data_clog_1 <- data_clog %>%
  filter(historical == "no") %>%
  mutate(regime = ifelse(v2x_regime != "3", v2x_regime, "2"),
         log_gdp = ifelse(log_gdp<6, min(data_clog$log_gdp[data_clog$log_gdp>6]),
                          ifelse(log_gdp>9, max(data_clog$log_gdp[data_clog$log_gdp<9]), log_gdp)),
         pop_urban = ifelse(pop_urban>80, max(data_clog$pop_urban[data_clog$pop_urban<80]), pop_urban)) %>%
  left_join(pop_df, by = "country") 

data_clog_1$regime <- as.factor(data_clog_1$regime)
data_clog_1$regime <- relevel(data_clog_1$regime, ref = "0")
data_clog_1$internet <- as.factor(data_clog_1$internet)
data_clog_1$internet <- relevel(data_clog_1$internet, ref = "no")

model_country <- gam(event ~ s(delays, k=4) + event_type +s(log_gdp, k=3)  
                     + regime + s(log_count, k=3) + s(log_population, k=3)+ s(fat_cum, k=3)
                     + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3),
                     family = binomial(link = "cloglog"), data = data_clog_1)


summary(model_country)
gratia::draw(model) 

################
df <- filter(data_baseline, event_type == "Protests", number_type>10)

model_protest <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                     + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
                     + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                     family = binomial(link = "cloglog"), data = df)

summary(model_protest)
gratia::draw(model_protest) 

########################
df <- filter(data_baseline, event_type == "Battles", number_type>10)

model_battles <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                     + regime + internet + s(log_count, k=3) + s(log_population, k=3)+ s(fat_cum, k=3)
                     + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                     family = binomial(link = "cloglog"), data = df)

summary(model_battles)
gratia::draw(model_battles) 

#################

df <- filter(data_baseline, event_type == "Riots", number_type>10)

model_riots <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                   + regime + internet + s(log_count, k=3) + s(log_population, k=3)+ s(fat_cum, k=3)
                   + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                   family = binomial(link = "cloglog"), data = df)

summary(model_riots)
gratia::draw(model_riots) 

#################

df <- filter(data_baseline, event_type == "Strategic developments", number_type>10)

model_strat <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                   + regime + internet + s(log_count, k=3) + s(log_population, k=3)+ s(fat_cum, k=3)
                   + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                   family = binomial(link = "cloglog"), data = df)

summary(model_strat)
gratia::draw(model_strat) 

#################

df <- filter(data_baseline, event_type == "Violence against civilians", number_type>10)

model_viol <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                  + regime + internet + s(log_count, k=3) + s(log_population, k=3)+ s(fat_cum, k=3)
                  + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                  family = binomial(link = "cloglog"), data = df)

summary(model_viol)
gratia::draw(model_viol) 

#################

df <- filter(data_baseline, event_type == "Explosions/Remote violence", number_type>10)

model_explo <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                   + regime + internet + s(log_count, k=3) + s(log_population, k=3)+ s(fat_cum, k=3)
                   + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                   family = binomial(link = "cloglog"), data = df)

summary(model_explo)
gratia::draw(model_explo) 

############

data_som <- data_clog_1 %>%
  filter(country == "Sudan")

model_1 <- gam(event ~ s(delays, k=3) + event_type 
                + s(log_pop, k=4)  + s(log_border, k=4) + s(log_distance, k=4) + s(log_fat, k=3),
               family = binomial(link = "cloglog"), data = data_som)

summary(model_1)
gratia::draw(model_1) 


############

data_sud <- data_clog_1 %>%
  filter(country == "Sudan")


model_sud <- gam(event ~ s(delays,by = event_type , k=4)  
               + s(log_pop, k=4)  + s(log_border, k=4) + s(log_distance, k=4)  + s(log_fat, k=4),
               family = binomial(link = "cloglog"), data = data_sud)

summary(model_sud)
gratia::draw(model_sud) 

############

data_cam <- data_clog_1 %>%
  filter(country == "Cameroon")


model_cam <- gam(event ~ s(delays,by = event_type , k=4)
                 + s(log_pop, k=4)  + s(log_border, k=4) + s(log_distance, k=4) + s(log_fat, k=4),
                 family = binomial(link = "cloglog"), data = data_cam)

summary(model_cam)
gratia::draw(model_cam) 




####PLOT CLEAN

model_general <- gam(event ~ s(delays,by = event_type , k=3) + s(log_gdp, k=3)  
                     + regime + internet + s(log_population, k=3) + s(fat_cum, k=3)
                     + s(v2mecenefm, k = 3) +  s(v2meslfcen, k=3) ,
                     family = binomial(link = "cloglog"), data = data_baseline)

model_general_2 <- gam(event ~ s(delays,by = event_type , k=3) + s(log_gdp, k=3)  
                       + regime + internet + s(log_population, k=3) + s(fat_cum, k=3)
                       + s(v2mecenefm, k = 3) +  s(v2meslfcen, k=3) ,
                       family = binomial(link = "cloglog"), data = data_baseline)

summary(model_general)
gratia::draw(model_general) 





