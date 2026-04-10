library(devtools)
options(timeout = 600)
install_github("PPgp/wpp2022")
library(wpp2022)
data(pop1)
pop1 <- pop1 %>%
  select(name, `2021`) %>%
  mutate(name = case_when(
    name == "Cote d'Ivoire" ~ "Ivory Coast",
    name == "Congo" ~ "Republic of Congo",
    name == "Cabo Verde" ~ "Cape Verde",
    name == "Democratic Republic of the Congo" ~ "Democratic Republic of Congo",
    name == "Eswatini" ~ "eSwatini",
    name == "United Republic of Tanzania" ~ "Tanzania",
    TRUE ~ name
  ))

pop_df <- data.frame(country = unique(data_final$country)) %>%
  left_join(pop1, by = c("country" = "name")) %>%
  rename(population = `2021`) %>%
  mutate(log_population = log(population))


####

