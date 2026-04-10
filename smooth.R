
terms <- c("s(log_gdp)",
           "s(log_population)",
           "s(fat_cum)",
           "s(v2mecenefm)",
           "s(v2meslfcen)")

newdat <- data.frame(
  delays = 1,
  event_type = "Battles",
  regime = "0",
  internet = "no",
  log_gdp = seq(min(data_baseline$log_gdp), max(data_baseline$log_gdp), length.out = 200),        # these are ignored anyway
  log_population = seq(min(data_baseline$log_population), max(data_baseline$log_population), length.out = 200),
  fat_cum = seq(min(data_baseline$fat_cum), max(data_baseline$fat_cum), length.out = 200),
  v2meslfcen = seq(min(data_baseline$v2meslfcen), max(data_baseline$v2meslfcen), length.out = 200),
  v2mecenefm = seq(min(data_baseline$v2mecenefm), max(data_baseline$v2mecenefm), length.out = 200)
)

k = 4
term_name <- c("log GDP", "log POP", "log FATALITY", "GOVCENSOR", "SELFCENSOR")
plot_list <- list()
for (term in terms){
  
    plot_data_final <- data.frame()
  
    k = k+1
    
    coeff <- predict(model_general, newdata =newdat, type = "terms", terms = term, se.fit = TRUE)
    lower <- coeff$fit - 2 * coeff$se.fit
    upper <- coeff$fit + 2 * coeff$se.fit
    fit <- coeff$fit
    
    colnames(fit) <- NULL
    colnames(lower) <- NULL
    colnames(upper) <- NULL
    
    plot_data_final <- data.frame(
      delays = newdat[,k],
      coeff = fit,
      lower = lower,
      upper = upper)
  
  plot <- ggplot(plot_data_final,
                 aes(x = delays,
                     y = coeff)) +
    
    # --- CI ribbon (shadow) ---
    geom_ribbon(aes(ymin = lower,
                    ymax = upper),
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
      limits = c(-1.1, 0.6)
    ) +
    labs(
      x = term_name[k-4],
      y = ifelse(k %in% c(5,8), "Partial effect", "")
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

p <- (plot_list[[1]] + plot_list[[2]] + plot_list[[3]] + plot_list[[4]]+ plot_list[[5]])+ 
  plot_layout(nrow = 2, ncol = 3, guides = "collect") &
  theme(legend.position = "bottom")

print(p)

ggsave("smooth.pdf",plot = p, width = 9, height = 6, units = "in", dpi = 300)

