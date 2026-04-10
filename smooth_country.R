
country <- c("Cameroon", "Sudan")

data_country <- data_clog_1 %>%
  filter(country %in% c("Cameroon", "Sudan"))

model <- list(model_cam, model_sud)

terms <- c("s(log_pop)",
           "s(log_border)",
           "s(log_distance)",
           "s(log_fat)")

newdat <- data.frame(
  delays = 1,
  event_type = "Battles",
  log_pop = seq(min(data_country$log_pop), max(data_country$log_pop), length.out = 200),        # these are ignored anyway
  log_border = seq(min(data_country$log_border), max(data_country$log_border), length.out = 200),
  log_distance = seq(min(data_country$log_distance), max(data_country$log_distance), length.out = 200),
  log_fat = seq(min(data_country$log_fat), max(data_country$log_fat), length.out = 200)
)

k = 2
plot_list <- list()
for (term in terms){
  
  plot_data_final <- data.frame()
  
  k = k+1
  
  for (i in 1:2) {
    
    
    coeff <- predict(model[[i]], newdata =newdat, type = "terms", terms = term, se.fit = TRUE)
    lower <- coeff$fit - 2 * coeff$se.fit
    upper <- coeff$fit + 2 * coeff$se.fit
    fit <- coeff$fit
    
    colnames(fit) <- NULL
    colnames(lower) <- NULL
    colnames(upper) <- NULL
    
    plot_data <- data.frame(
      delays = newdat[,k],
      coeff = fit,
      lower = lower,
      upper = upper,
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
      limits = c(-4, 5)
    ) +
    labs(
      x = terms[k-2],
      y = "Partial effect",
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
  
  plot_list[[term]] <- plot
  print(term)
}

p <- (plot_list[[1]] + plot_list[[2]] + plot_list[[3]] + plot_list[[4]])+
  plot_layout(nrow = 2, ncol = 2, guides = "collect") &
  theme(legend.position = "bottom")

print(p)

ggsave("event_smooth.pdf",plot = p, width = 8, height = 8, units = "in", dpi = 300)

