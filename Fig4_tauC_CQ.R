library(dplyr)
library(gridExtra)

CQ_data_2000 <- lapply(CQ_data, function(df) {
  df %>% filter(Date >= as.Date("2000-01-01"))})
solutes <- c("Ca", "Mg", "Na", "K", "SO4", "Cl","SiO2")

CQ_2000 <- matrix(NA, nrow = length(CQ_data_2000), ncol = length(solutes),
                  dimnames = list(seq_along(CQ_data_2000), solutes))

for (i in seq_along(CQ_data_2000)) {
  df <- CQ_data_2000[[i]]
  
  if ("Discharge_m3s" %in% names(df) && any(!is.na(df$Discharge_m3s))) {
    
    for (solute in solutes) {
      if (solute %in% names(df) && any(!is.na(df[[solute]]))) {
        model <- tryCatch(
          lm(log(df[[solute]]) ~ log(df$Discharge_m3s), data = df, na.action = na.omit),
          error = function(e) NULL)
        if (!is.null(model)) {CQ_2000[i, solute] <- coef(model)[2]}}}}}

CQ_data_2000_df <- as.data.frame(CQ_2000)
CQ_data_2000_df$Watershed_ID <- seq_along(CQ_data_2000)

solutes <- c("Ca", "Mg", "Na", "K", "SO4", "Cl", "SiO2")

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



plot_list <- lapply(seq_along(solutes), function(i) {
  solute <- solutes[i]
  
  p <- ggplot(data = data.frame(
    CQ = CQ_data_2000_df[[solute]],
    Tau = tau_2000_df[[paste0(solute, "_tau")]],
    Ecoregion = ecoregionS
  ), aes(x = CQ, y = Tau, color = Ecoregion)) +
    annotate("rect", xmin = -Inf, xmax = -0.2, ymin = -Inf, ymax = Inf,
             fill = "#CC8989", alpha = 0.44) +
    annotate("rect", xmin = 0.2, xmax = Inf, ymin = -Inf, ymax = Inf,
             fill = "#87A8CC", alpha = 0.44) +
    
    geom_point(size = 3, alpha = 1, stroke = 0) +
    geom_vline(xintercept = c(0.2, -0.2), linetype = "dashed", color = "black") +
    geom_hline(yintercept = 0, linetype = "solid", color = "black") +
    coord_cartesian(xlim = c(-1, 1), ylim = c(-0.7, 0.7)) +
    scale_color_manual(values = ecoregion_colors) +
    labs(x = "C-Q Slope", y = "Tau") +
    theme_minimal() +
    theme(
      legend.position = "none",
      panel.border = element_rect(color = "black", fill = NA, size = 1),
      plot.title = element_blank()\  )
  
  
  row_index <- ceiling(i / 4)
  col_index <- ((i - 1) %% 4) + 1
  
  if (row_index == 1) {
    p <- p + theme(
      axis.title.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank() ) }
  p})

grid.arrange(grobs = plot_list, ncol = 4)

