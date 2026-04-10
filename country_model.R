library(patchwork)

event_type <- as.character(unique(data_final$event_type))

plot_data_final <- data.frame(delays = as.numeric(),
                              prob = as.numeric(),
                              type = as.character())
data_baseline <- data_clog_1 %>%
  mutate(type = as.character(event_type),
         fat_cum = log(fat_cum+1))

for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
                       + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
                       + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
                       family = binomial(link = "cloglog"), data = df)
  
  prob_fit <- model$coefficients[1] + predict(model, type = "terms")[, "s(delays)"]
  delays <- model$model$delays
  ord <- order(delays)
  plot_data <- data.frame(
    delays = delays[ord],
    prob = 1-exp(-exp(prob_fit[ord])),
    type = k
  )
  
  plot_data_final <- rbind(plot_data_final, plot_data)
  print(k)
}



baseline_plot <- ggplot(plot_data_final, aes(x = delays, y = prob, colour = type)) +
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  scale_x_continuous(
    breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    #limits = c(0, 1),  
    breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Delays",
    y = "Reporting Probability (Hazard)",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(baseline_plot)

ggsave("baseline_sage.pdf",plot = baseline_plot, width = 8, height = 4, units = "in", dpi = 300)

##############################################################################


####LOG GDP

plot_data_final <- data.frame()


for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(log_gdp)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



gdp_plot <- ggplot(plot_data_final, aes(x = log_gdp, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_x_continuous(
    breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),  
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Log GDP",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(gdp_plot)

ggsave("gdp.pdf",plot = gdp_plot, width = 8, height = 4, units = "in", dpi = 300)

####log_count

plot_data_final <- data.frame()


for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(log_count)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



count_plot <- ggplot(plot_data_final, aes(x = log_count, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_x_continuous(
    #breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),  
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Log COUNT",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(count_plot)

ggsave("count_plot.pdf",plot = count_plot, width = 8, height = 4, units = "in", dpi = 300)


####log_population

plot_data_final <- data.frame()

for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(log_population)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



population_plot <- ggplot(plot_data_final, aes(x = log_population, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  ylim(-1,1)+
  scale_x_continuous(
    #breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),  
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Log POPULATION",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(population_plot)

ggsave("population_plot.pdf",plot = population_plot, width = 8, height = 4, units = "in", dpi = 300)


####fat_cum

plot_data_final <- data.frame()

for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(fat_cum)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



fat_plot <- ggplot(plot_data_final, aes(x = fat_cum, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_x_continuous(
    #breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),   
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Cumulative fatalities",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(fat_plot)

ggsave("fat_plot.pdf",plot = fat_plot, width = 8, height = 4, units = "in", dpi = 300)

####v2mecenefm

plot_data_final <- data.frame()

for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(v2mecenefm)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



gov_plot <- ggplot(plot_data_final, aes(x = v2mecenefm, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_x_continuous(
    #breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),   
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Government censorship",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(gov_plot)

ggsave("gov_plot.pdf",plot = gov_plot, width = 8, height = 4, units = "in", dpi = 300)


####v2mecenefi

plot_data_final <- data.frame()


for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(v2mecenefi)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



internet_plot <- ggplot(plot_data_final, aes(x = v2mecenefi, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_x_continuous(
    #breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),  
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Internet censorship",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(internet_plot)

ggsave("internet_plot.pdf",plot = internet_plot, width = 8, height = 4, units = "in", dpi = 300)


####v2meslfcen

plot_data_final <- data.frame()

for (k in event_type){
  df <- filter(data_baseline, type == k, number_type>10)
  model <- gam(event ~ s(delays, k=3) + s(log_gdp, k=3)  
               + regime + internet + s(log_count, k=3) + s(log_population, k=3) + s(fat_cum, k=3)
               + s(v2mecenefm, k = 3) + s(v2mecenefi, k=3)+ s(v2meslfcen, k=3) ,
               family = binomial(link = "cloglog"), data = df)
  
  coeff <- smooth_estimates(model, select = "s(v2meslfcen)")
  coeff$type <- k
  
  
  plot_data_final <- rbind(plot_data_final, coeff)
  print(k)
}



self_plot <- ggplot(plot_data_final, aes(x = v2meslfcen, y = .estimate, colour = type)) +
  # geom_ribbon(aes(ymin = .estimate - .se,
  #                 ymax = .estimate + .se,
  #                 fill = type), alpha = 0.3, colour = NA)+
  # scale_fill_lancet(guide = "none")+
  scale_color_lancet() +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_x_continuous(
    #breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    limits = c(-1, 1),    
    #breaks = seq(0, 1, by = 0.1),
    minor_breaks = NULL
  ) +
  labs(
    x = "Self censorship",
    y = "Partial Effect",
    colour = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(
      colour = "black", fill = NA, linewidth = 1
    ),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )
print(self_plot)

ggsave("self_plot_plot.pdf",plot = self_plot, width = 8, height = 4, units = "in", dpi = 300)





p <- (gdp_plot + count_plot + population_plot+  fat_plot + gov_plot + internet_plot + self_plot)+
  plot_layout(nrow = 4, ncol = 2, guides = "collect") &
  theme(legend.position = "bottom")



ggsave("smooth.pdf",plot = p, width = 8, height = 10, units = "in", dpi = 300)
