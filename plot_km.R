library(tidyverse)
library(survival)
library(survminer)
library(ggsci)


df_surv <- data_final %>%
  mutate(status = 1) %>%
  filter(historical == "no")

surv_object <- Surv(time = df_surv$delays, event = df_surv$status)
km_fit <- survfit(surv_object ~ event_type, data = df_surv)

km <- ggsurvplot(
  km_fit,                    # the fitted survival model
  data = df_surv,
  xlim = c(0,19.5),
  break.time.by = 1,
  size = 0.5,
  conf.int = TRUE,           # plots the confidence intervals around survival curves
  risk.table = TRUE,  
  conf.int.style = "step", # adds a risk table below the plot
  legend.title = "Event Type",     # label for the legend
  legend.labs = unique(df_surv$event_type),  # group labels in the legend
  xlab = "Delay (in Week)",             # label for the x-axis
  ylab = "Kaplan Meier Estimate",
  ggtheme = theme_minimal()  # minimal theme for a clean look
)


plot_km <- km$plot + 
  scale_color_lancet() +
  theme(
    panel.grid.major = element_blank(),  # remove major grid lines
    panel.grid.minor = element_blank(),  # remove minor grid lines
    panel.border = element_rect(color = "black", fill = NA, size = 1),  # add black border
    panel.background = element_blank()
  ) +
  theme(
    legend.background = element_rect(color = "black", fill = "white", size = 0.5, linetype = "solid"),
    legend.key = element_rect(fill = "white", color = "black")
  )

print(plot_km)

ggsave("plot_km.pdf",plot = plot_km, width = 8, height = 5, units = "in", dpi = 300)

########


surv_object_gen <- Surv(time = df_surv$delays, event = df_surv$status)
km_fit_gen <- survfit(surv_object_gen ~ 1, data = df_surv)

km_gen <- ggsurvplot(
  km_fit_gen,                    # the fitted survival model
  data = df_surv,
  xlim = c(0,100),
  break.time.by = 10,
  conf.int = TRUE,           # plots the confidence intervals around survival curves
  risk.table = TRUE, # adds a risk table below the plot
  conf.int.style = "step", # adds a risk table below the plot
  size = 0.5,
  xlab = "Delay (in Week)",             # label for the x-axis
  ylab = "Kaplan Meier Estimate",  # label for the y-axis
  ggtheme = theme_minimal()  # minimal theme for a clean look
)


plot_km_gen <- km_gen$plot + 
  scale_color_lancet() +
  scale_fill_lancet()+
  geom_vline(xintercept = 20, color = "black", linetype = "dotted", size = 1) + 
  theme(legend.position = "none")+
  theme(
    panel.grid.major = element_blank(),  # remove major grid lines
    panel.grid.minor = element_blank(),  # remove minor grid lines
    panel.border = element_rect(color = "black", fill = NA, size = 1),  # add black border
    panel.background = element_blank()
  )

print(plot_km_gen)

ggsave("plot_km_gen.pdf",plot = plot_km_gen, width = 8, height = 4, units = "in", dpi = 300)
