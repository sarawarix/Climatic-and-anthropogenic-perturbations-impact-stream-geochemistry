library(ggplot2)
library(maps)
library(gridExtra)


si_table_40 <- tau_2000_df[index_si, ]
si_table_40$gauge_id    <- camels_topo_sf$gauge_id[index_si]
si_table_40$area_gages2 <- camels_topo_sf$area_gages2[index_si]
si_table_40$gauge_name  <- camels_data$gauge_name[index_si]
si_table_40$si <- ifelse(is.na(si_table_40$SiO2_tau), 0, 1)
write.csv(si_table_40, file="/Users/u1322101/Library/CloudStorage/OneDrive-UniversityofUtah/Documents_OneDrive/Mines/Research/Writing/EarthsFuture/R1/si_table_40.csv", row.names=FALSE)

us_states <- map_data("state")


plot_data_all <- data.frame(
  lon       = camels_topo$gauge_lon,
  lat       = camels_topo$gauge_lat,
  ecoregion = camels_topo_sf$NA_L1CODE.x
)

plot_data_indexed <- data.frame(
  lon       = camels_topo$gauge_lon[index_si],
  lat       = camels_topo$gauge_lat[index_si],
  ecoregion = camels_topo_sf$NA_L1CODE.x[index_si]
)

plot_data_si <- data.frame(
  lon       = camels_topo$gauge_lon[index_si],
  lat       = camels_topo$gauge_lat[index_si],
  ecoregion = camels_topo_sf$NA_L1CODE.x[index_si]
)

ecoregion_colors <- c(
  "8"  = "#1E4D27",  # Eastern Temperate Forests 
  "5"  = "#8AC985",  # Northern Forests
  "9"  = "#FFBC00",  # Great Plains 
  "6"  = "#48A4E3",  # Northwestern Forested Mountains
  "10" = "#C94905",  # North American Deserts 
  "13" = "#BF6196",  # Temperate Sierras
  "11" = "#C44E66",  # Mediterranean California 
  "7"  = "#0B5DA2"   # Marine West Coast Forest 
)


plot1 <- ggplot() +
  geom_polygon(
    data = us_states,
    aes(x = long, y = lat, group = group),
    fill = "white", color = "black", size = 0.3
  ) +
  geom_point(
    data = plot_data_all,
    aes(x = lon, y = lat, color = ecoregion),
    size = 1
  ) +
  scale_color_manual(values = ecoregion_colors) +
  coord_quickmap() +
  labs(title = "All Data") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5)
  )

plot2 <- ggplot() +
  geom_polygon(
    data = us_states,
    aes(x = long, y = lat, group = group),
    fill = "white", color = "black", size = 0.3
  ) +
  geom_point(
    data = plot_data_indexed,
    aes(x = lon, y = lat, color = ecoregion),
    size = 1
  ) +
  scale_color_manual(values = ecoregion_colors) +
  coord_quickmap() +
  labs(title = "Selected Data (index_si)") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5)
  )

plot3 <- ggplot() +
  geom_polygon(
    data = us_states,
    aes(x = long, y = lat, group = group),
    fill = "white", color = "black", size = 0.3
  ) +
  geom_point(
    data = plot_data_si,
    aes(x = lon, y = lat, color = ecoregion),
    size = 1
  ) +
  scale_color_manual(values = ecoregion_colors) +
  coord_quickmap() +
  labs(title = "SiO2 Data (Non-NA; index_si)") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5)
  )

grid.arrange(plot1, plot2, plot3, nrow = 3)
