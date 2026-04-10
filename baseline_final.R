library(patchwork)
library(ggsci)

############################

###############################


country <- c("Cameroon", "Sudan")

model <- list(model_cam, model_sud)

plot_list_bsln <- list()


for (k in event_type){
  
  plot_data_final <- data.frame()
  newdat <- data.frame(
    delays = seq(min(data_cam$delays), 20, length.out = 200),
    event_type = k,
    log_pop = 0,        # these are ignored anyway
    log_border = 0,
    log_distance = 0,
    log_fat = 0
  )
  
  a <- paste0('s(delays):event_type', k)
  
  for (i in 1:2) {
    
    coeff <- predict(model[[i]], newdata =newdat, type = "terms", terms = a, se.fit = TRUE)
    lower <- coeff$fit - 2 * coeff$se.fit+ as.numeric(model[[i]]$coefficients[1])
    upper <- coeff$fit + 2 * coeff$se.fit+ as.numeric(model[[i]]$coefficients[1])
    
    fit <- coeff$fit + as.numeric(model[[i]]$coefficients[1])
    colnames(fit) <- NULL
    colnames(lower) <- NULL
    colnames(upper) <- NULL
    
    plot_data <- data.frame(
      delays = newdat$delays,
      coeff = 1-exp(-exp(fit)),
      lower = 1-exp(-exp(lower)),
      upper = 1-exp(-exp(upper)),
      type = country[i])
    
    plot_data_final <- rbind(plot_data_final, plot_data)
  }
  
  
  
  
  plot <- ggplot(plot_data_final,
                 aes(x = delays,
                     y = coeff,
                     colour = type)) +
    
    # --- CI ribbon (shadow) ---
    geom_ribbon(aes(ymin = lower,
                    ymax = upper,
                    fill = type),
                alpha = 0.20,
                colour = NA) +
    
    scale_fill_lancet() +
    scale_color_lancet() +
    
    geom_line(linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed")+
    scale_x_continuous(
      #breaks = seq(1, 20, by = 1),
      minor_breaks = NULL
    ) +
    scale_y_continuous(
      minor_breaks = NULL,
      #limits = c(ifelse(k == "Protests", -33,-12), ifelse(k == "Protests", 5,3))
    ) +
    labs(
      x = paste0("Delays, ", k),
      y = ifelse(k %in% c("Riots", "Violence against civilians"),"Partial effect", ""),
      colour = "Country",
      fill = "Country"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
      axis.line = element_blank(),
      axis.ticks.length = unit(5, "pt"),
      axis.ticks = element_line(color = "black", linewidth = 0.8),
      axis.ticks.x = element_line(linetype = "dashed"),
      axis.ticks.y = element_line(linetype = "dashed")
    )
  
  plot_list_bsln[[k]] <- plot
  print(k)
}


p_bs <- (plot_list_bsln[[1]] + plot_list_bsln[[3]] + plot_list_bsln[[4]]+ plot_list_bsln[[5]] + plot_list_bsln[[6]] + plot_list_bsln[[2]])+
  plot_layout(nrow = 2, ncol = 3, guides = "collect") &
  theme(legend.position = "bottom")
print(p_bs)

ggsave("baseline_country.pdf",plot = p_bs, width = 10, height = 6, units = "in", dpi = 300)


####log_pop


###################GENERAL

plot_data_final <- data.frame()

for (k in event_type){
  a <- paste0('s(delays):event_type', k)
  
  newdat <- data.frame(
    delays = seq(min(data_final$delays), 20, length.out = 200),
    event_type = k,
    regime = "0",
    internet = "no",
    log_gdp = 0,        # these are ignored anyway
    log_population = 0,
    fat_cum = 0,
    v2meslfcen = 0,
    v2mecenefm = 0
  )
  
  coeff <- predict(model_general, newdata =newdat, type = "terms", terms = a, se.fit = TRUE)
  lower <- coeff$fit - 2 * coeff$se.fit+ as.numeric(model_general$coefficients[1])
  upper <- coeff$fit + 2 * coeff$se.fit+ as.numeric(model_general$coefficients[1])
  
  fit <- coeff$fit + as.numeric(model_general$coefficients[1])
  colnames(fit) <- NULL
  colnames(lower) <- NULL
  colnames(upper) <- NULL
  
  plot_data <- data.frame(
    delays = newdat$delays,
    coeff = 1-exp(-exp(fit)),
    lower = 1-exp(-exp(lower)),
    upper = 1-exp(-exp(upper)),
    type = k)
  
  plot_data_final <- rbind(plot_data_final, plot_data)
  print(k)
}



baseline_plot_general <- ggplot(plot_data_final,
                            aes(x = delays,
                                y = coeff,
                                colour = type)) +
  
  # --- CI ribbon (shadow) ---
  geom_ribbon(aes(ymin = lower,
                  ymax = upper,
                  fill = type),
              alpha = 0.20,
              colour = NA) +
  
  scale_fill_lancet() +
  scale_color_lancet() +
  
  geom_line(linewidth = 0.7) +
  
  scale_x_continuous(
    breaks = seq(1, 20, by = 1),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    minor_breaks = NULL,
    
  ) +
  labs(
    x = "Delays",
    y = "Reporting probability (baseline hazard)",
    colour = "Event type",
    fill = "Event type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
    axis.line = element_blank(),
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    axis.ticks.x = element_line(linetype = "dashed"),
    axis.ticks.y = element_line(linetype = "dashed")
  )

print(baseline_plot_general)

ggsave("baseline.pdf",plot = baseline_plot_general, width = 10, height = 6, units = "in", dpi = 300)
