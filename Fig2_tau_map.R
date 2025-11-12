library(ggplot2)
library(maps)
library(dplyr)
library(patchwork)  

usa_map <- map_data("state")

map_data <- tau_2000_df %>%
  mutate(lon = camels_topo$gauge_lon, lat = camels_topo$gauge_lat)


create_tau_map <- function(solute, show_legend = FALSE) {
  plot_data <- map_data %>%
    filter(!is.na(.data[[solute]]) & !is.na(Discharge_m3s))  
  
  ggplot() +
    coord_fixed(ratio = 1.3) +  
    geom_polygon(data = usa_map, aes(x = long, y = lat, group = group), 
                 fill = "gray40", color = "gray80", linewidth = 0.2) +  
    geom_point(data = plot_data, 
               aes(x = jitter_lon, y = jitter_lat, color = Discharge_m3s), 
               size = 5) +
    geom_point(data = plot_data, 
               aes(x = jitter_lon, y = jitter_lat, color = !!sym(solute)), 
               size = 2, shape = 16) +
    scale_color_gradient2(low = "red", mid = "white", high = "#0B69FF", 
                          midpoint = 0, limits = c(-0.7, 0.7), name = NULL) +  
    theme_minimal(base_family = "") +  
    theme(
      plot.background = element_rect(fill = "gray90", color = NA),
      panel.background = element_rect(fill = "gray90", color = NA),
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      panel.spacing = unit(0, "lines"),
      legend.position = ifelse(show_legend, "right", "none"),
      plot.title = element_text(size = 12, hjust = 0, face = "bold", margin = margin(b = -1)),
      plot.margin = margin(-5, -5, -5, -5) )}

plot_Ca   <- create_tau_map("Ca_tau")
plot_Mg   <- create_tau_map("Mg_tau")
plot_Na   <- create_tau_map("Na_tau")
plot_K    <- create_tau_map("K_tau")
plot_SO4  <- create_tau_map("SO4_tau")
plot_Cl   <- create_tau_map("Cl_tau")
plot_Si   <- create_tau_map("SiO2_tau", show_legend = TRUE)

placeholder_plot <- ggplot() + theme_void()

final_plot <- ((plot_Ca + plot_Mg + plot_Na + plot_K) /
                 (plot_SO4 + plot_Cl + plot_Si + placeholder_plot)) +
  plot_layout(guides = "collect") 

print(final_plot)

