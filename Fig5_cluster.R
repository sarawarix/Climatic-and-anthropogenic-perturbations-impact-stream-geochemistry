library(dplyr)
library(ggplot2)
library(maps)
library(tidyr)
library(patchwork)

selected_rows <- which(complete.cases(tau_2000_df$Discharge_m3s, 
                                      tau_2000_df$Ca_tau, tau_2000_df$Mg_tau, 
                                      tau_2000_df$Na_tau, tau_2000_df$K_tau, 
                                      tau_2000_df$SO4_tau, tau_2000_df$Cl_tau, 
                                      tau_2000_df$pet_tau))

tau_2000_index <- tau_2000_df[selected_rows, ] %>%
  select(-SiO2_tau, -Ecoregion, -pet_tau,  -Temp)  

set.seed(123)
optimal_k <- 4  
kmeans_result <- kmeans(tau_2000_index, centers = optimal_k, nstart = 25)

long_data <- tau_2000_index %>%
  mutate(Cluster = tau_2000_index_camels$Cluster) %>%
  pivot_longer(cols = -Cluster, names_to = "Variable", values_to = "Value")

solute_order <- c("SO4_tau", "Ca_tau", "Mg_tau", "Na_tau", "Cl_tau", "K_tau", "Discharge_m3s")
long_data$Variable <- factor(long_data$Variable, levels = solute_order)

cluster_colors <- c("1" = "#440154",  
                    "2" = "#2A788E",  
                    "3" = "#F4BA14",  
                    "4" = "#F46240")  

violin_plot <- ggplot(long_data, aes(x = Variable, y = Value, fill = Cluster)) +
  geom_violin(scale = "width", alpha = 0.7) +  
  geom_hline(yintercept = 0, color = "black", linetype = "solid") +  
  facet_wrap(~Cluster, nrow = 1) +  # Group by cluster, 1 row
  scale_fill_manual(name = "Cluster", values = cluster_colors) +  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),  
    axis.title = element_blank(), 
    legend.position = "none",  
    panel.grid.major.x = element_line(color = "gray80"),  
    panel.grid.minor = element_blank(), 
    plot.margin = margin(0, 0, 0, 0)  
  ) +
  ylim(-0.7, 0.7) 


usa_map <- map_data("state")

map_plot <- ggplot() +
  geom_polygon(data = usa_map, aes(x = long, y = lat, group = group),
               fill = "lightgray", color = "black", alpha = 0.5) +
  geom_point(data = tau_2000_index_camels, aes(x = gauge_lon, y = gauge_lat, color = Cluster),
             size = 4, alpha = 1) +
  scale_color_manual(name = "Cluster", values = cluster_colors) + 
  coord_fixed(1.3) +  
  theme_minimal() +
  theme(
    axis.text = element_blank(),  
    axis.title = element_blank(), 
    axis.ticks = element_blank(), 
    panel.grid = element_blank(), 
    legend.position = "none",  
    plot.margin = margin(0, 0, 0, 0)  
  )

final_plot <- violin_plot / map_plot + plot_layout(heights = c(0.6, 1)) 
print(final_plot)
