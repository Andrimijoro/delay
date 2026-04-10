newdata_now <- data_baseline %>%
  filter(event_date <= as.Date("2024-07-07")+ 7*20, 
         event_date >= as.Date("2024-07-07") ,
         date_id <= as.Date("2024-07-07") + 7*21) 
 
newdata_now$hazard <- predict(model_general, newdata_now, type = "response")

newdata_now <- newdata_now %>%
  arrange(id, delays) %>%
  group_by(id) %>%
  mutate(S = cumprod(1 - hazard)) %>%
  mutate(F = 1-S) %>%
  filter(delays == max(delays)) %>%
  ungroup()%>%
  select(delays, event_date, event_type, log_gdp, regime , internet, log_population, fat_cum, v2mecenefm, v2meslfcen, F) %>%
  distinct()

newdata_com <- data_baseline %>%
  filter(event_date <= as.Date("2024-07-07")+ 7*20, 
         event_date >= as.Date("2024-07-07") ,
         date_id <= as.Date("2024-07-07") + 7*21) %>%
  group_by(id) %>%
  filter(delays == max(delays)) %>%
  ungroup()%>%c
  group_by(event_date)%>%
  mutate(delays_bef = max(delays)) %>%
  ungroup()%>%
  mutate(d = as.numeric(difftime(as.Date("2024-12-01"), event_date, units = "days"))) %>%
  mutate(delays = ifelse(d %% 7 == 0, d/7, floor(d/7)+1)) #%>%
  tally()
  group_by(delays, event_type, log_gdp, regime , internet, log_population, fat_cum, v2mecenefm, v2meslfcen) %>%
  tally() %>%
  ungroup() %>%
  left_join(newdata_now, by = c("delays" , "event_type", "log_gdp", "regime" , 
                                "internet", "log_population", "fat_cum", "v2mecenefm", "v2meslfcen")) %>%
  mutate(n_cast = n/F) %>%
  group_by(event_date) %>%
  tally()
  

  
  
  ###miverina
  
  
data_brut <- data %>%
  filter(date_id == "2024-06-30") %>%
  mutate(event_date = event_date + (5 - wday(event_date, week_start = 1)))%>%
  mutate(d = as.numeric(difftime(timestamp_date, event_date, units = "days")), 
         d_c = as.numeric(difftime(as.Date("2024-06-26"), event_date, units = "days"))) %>%
  mutate(delays = ifelse(d %% 7 == 0, d/7, floor(d/7)+1), 
         delays_c = ifelse(d_c %% 7 == 0, d_c/7, floor(d_c/7)+1)) %>%
  group_by(event_date) %>%
  summarise(N = n(), delays = max(delays_c))

data_true <- data %>%
  filter(date_id == "2024-12-29", event_date <= "2024-06-21" ) %>%
  mutate(event_date = event_date + (5 - wday(event_date, week_start = 1))) %>%
  group_by(event_date) %>%
  summarise(Y= n()) %>%
  left_join(data_brut, by = "event_date") %>%
  filter(event_date >= "2024-01-01") %>%
  mutate(delays = ifelse(delays > 20, 20, delays))


model_general_2 <- gam(event ~ s(delays),
                       family = binomial(link = "cloglog"), data = data_baseline)

summary(model_general_2)
gratia::draw(model_general_2) 

data_true$h <- predict(model_general_2, data_true, type = "response")

data_true <- data_true %>%
  arrange(delays) 

for(i in 1:length(data_true$delays)){
  if(i< 21){
    data_true$F[i] <- 1-prod(1-data_true$h[1:i])
  } else {
    data_true$F[i] <- 1-prod(1-data_true$h[1:20])
  }
}

data_true$Yn <- data_true$N/data_true$F
