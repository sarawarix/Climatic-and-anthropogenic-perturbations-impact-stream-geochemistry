library(ggplot2)
library(patchwork)

ecoregion_colors <- c(
  "8"  = "#1E4D27",  # Eastern Temperate Forests 
  "5"  = "#8AC985",  # Northern Forests 
  "9"  = "#FFBC00",  # Great Plains
  "6"  = "#48A4E3",  # Northwestern Forested Mountains 
  "10" = "#C94905",  # North American Deserts 
  "13" = "#BF6196",  # Temperate Sierras 
  "11" = "#C44E66",  # Mediterranean California 
  "7"  = "#0B5DA2")   # Marine West Coast Forest

scatter_plot <- function(y_var, solute_annotation, show_x = FALSE, show_y = FALSE) {
  ggplot(tau_2000_df, aes(x = Discharge_m3s, y = !!sym(y_var), color = Ecoregion)) +
    geom_hline(yintercept = 0, color = "black", size = 0.5) +
    geom_vline(xintercept = 0, color = "black", size = 0.5) +
    geom_point(size = 4, alpha = 1, stroke = 0) +
    coord_cartesian(xlim = c(-0.7, 0.7), ylim = c(-0.7, 0.7)) +

        labs(x = if (show_x) expression(tau[Q]) else NULL,
         y = if (show_y) expression(tau[C]) else NULL) +
             annotate("text", x = -0.68, y = 0.62, 
             label = solute_annotation, parse = TRUE,
             hjust = 0, size = 6, family = "Myriad Pro Bold") +
    scale_color_manual(values = ecoregion_colors, guide = "none") +
    theme_minimal() +
    theme(
      panel.border = element_rect(color = "black", fill = NA, size = 1),
      text = element_text(family = "Myriad Pro"),
      axis.text.x = if (show_x) element_text(size = 20) else element_blank(),
      axis.title.x = if (show_x) element_text(size = 20) else element_blank(),
      axis.text.y = if (show_y) element_text(size = 20) else element_blank(),
      axis.title.y = if (show_y) element_text(size = 20) else element_blank(),
      plot.margin = margin(1.3, 1.3, 1.3, 1.3, unit = "mm"))}

p1 <- scatter_plot("Ca_tau",   "Ca^{\"2+\"}",    show_x = FALSE, show_y = TRUE)
p2 <- scatter_plot("Mg_tau",   "Mg^{\"2+\"}",    show_x = FALSE, show_y = FALSE)
p3 <- scatter_plot("Na_tau",   "Na^{\"+\"}",     show_x = FALSE, show_y = FALSE)
p4 <- scatter_plot("K_tau",    "K^{\"+\"}",      show_x = FALSE, show_y = FALSE)
p5 <- scatter_plot("SO4_tau",  "SO[4]^{\"2-\"}", show_x = TRUE,  show_y = TRUE)
p6 <- scatter_plot("Cl_tau",   "Cl^{\"-\"}",     show_x = TRUE,  show_y = FALSE)
p7 <- scatter_plot("SiO2_tau", "SiO[2]",        show_x = TRUE,  show_y = FALSE)

final_plot <- p1 + p2 + p3 + p4 +
  p5 + p6 + p7 + patchwork::plot_spacer() +
  plot_layout(ncol = 4)

final_plot


