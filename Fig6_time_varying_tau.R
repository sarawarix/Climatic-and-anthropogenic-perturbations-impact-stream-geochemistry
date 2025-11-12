library(dplyr)
library(lubridate)
library(rkt)
library(ggplot2)
library(patchwork)
library(readr)
library(scales)  

start_year <- 1970
end_year <- 2024  
window_offset <- 5    
min_obs <- 10         
min_years <- 5        

 


seasonal_mann_kendall <- function(df, variable_name, min_obs = 10, min_years = 5) {
  df <- df %>% filter(!is.na(.data[[variable_name]]))
  if (nrow(df) < min_obs) return(NA)
  
  start_year_local <- min(year(df$Date), na.rm = TRUE)
  end_year_local <- max(year(df$Date), na.rm = TRUE)
  if ((end_year_local - start_year_local) < min_years) return(NA)
  
  df$year_numeric <- year(df$Date) + yday(df$Date) / 365.25
  df$season <- month(df$Date)
  
  smk_result <- tryCatch({
    rkt::rkt(date = df$year_numeric, y = df[[variable_name]], block = df$season, rep = "a", correct = TRUE)
  }, error = function(e) NA)
  return(smk_result$tau)}

compute_smk_for_solute_sym <- function(solute, ecoregions) {
  valid_indices <- which(unlist(tau_2000_df$Ecoregion) %in% ecoregions)
  valid_indices <- as.integer(valid_indices)
  valid_indices <- valid_indices[valid_indices %in% seq_along(CQ_data)]
  
  SMK_results <- list()
  
  for (center_year in start_year:end_year) {
    window_start <- center_year - window_offset
    window_end <- center_year + window_offset
    
    results <- sapply(valid_indices, function(i) {
      if (i > length(CQ_data) || is.null(CQ_data[[i]])) { return(NA) }
      
      df <- CQ_data[[i]]
      if (!(solute %in% names(df))) { return(NA) }
      
      # Filter data for the symmetric window (inclusive)
      df_bin <- df %>% filter(year(Date) >= window_start & year(Date) <= window_end)
      if (nrow(df_bin) < min_obs) { return(NA) }
      
      tau_value <- seasonal_mann_kendall(df_bin, solute, min_obs = min_obs, min_years = min_years)
      return(tau_value)
    }, simplify = TRUE)
    
    SMK_results[[as.character(center_year)]] <- results}
  
  SMK_results_df <- do.call(rbind, lapply(names(SMK_results), function(year) {
    taus <- unlist(SMK_results[[year]])
    if (length(taus) == 0) return(NULL)
    data.frame(Year = as.numeric(year), Tau = taus) }))
  
  if (is.null(SMK_results_df) || nrow(SMK_results_df) == 0) {
    return(data.frame(Year = numeric(), mean_tau = numeric(), q25 = numeric(), q75 = numeric()))}
  
  SMK_results_df <- SMK_results_df %>% 
    filter(!is.na(Tau)) %>%
    group_by(Year) %>%
    summarise(mean_tau = mean(Tau, na.rm = TRUE),
              q25 = quantile(Tau, 0.25, na.rm = TRUE),
              q75 = quantile(Tau, 0.75, na.rm = TRUE))
  
  return(SMK_results_df)}



plot_smk_results <- function(SMK_results_df, solute, ecoregion_color, remove_x_labels = FALSE) {
  p <- ggplot(SMK_results_df, aes(x = Year))
  
  if (all(c("q25", "q75") %in% names(SMK_results_df))) {
    p <- p + geom_ribbon(aes(ymin = q25, ymax = q75), fill = ecoregion_color, alpha = 0.4)
  }
  
  p <- p +
    geom_hline(yintercept = 0, color = "black", linewidth = 1, alpha = 0.6) +
    geom_line(aes(y = mean_tau), color = ecoregion_color, linewidth = 1.2, alpha = 1) +
    labs(x = if (remove_x_labels) NULL else "Year", 
         y = paste0("T_", solute)) +
    scale_x_continuous(limits = c(start_year, end_year), breaks = seq(start_year, end_year, by = 5)) +
    scale_y_continuous(name = paste0("T_", solute), limits = c(-0.5, 0.5)) +
    theme_minimal() +
    theme(
      axis.text.x = if (remove_x_labels) element_blank() else element_text(angle = 45, hjust = 1, size = 12),
      axis.text.y = element_text(size = 12),
      axis.title = element_text(size = 14),
      plot.title = element_blank(),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_line(color = "gray95"),
      axis.title.x = if (remove_x_labels) element_blank() else element_text(size = 14)
    )
  return(p)
}


SMK_SO4_NW     <- compute_smk_for_solute_sym("SO4", c("NW Forests", "Deserts", "Sierras"))
SMK_SO4_East   <- compute_smk_for_solute_sym("SO4", c("Eastern Temperate Forests", "Northern Forests"))
SMK_SiO2_All   <- compute_smk_for_solute_sym("SiO2", unique(tau_2000_df$Ecoregion)) 

subplot_1 <- plot_smk_results(SMK_SO4_NW, "SO4", "#48A4E3", remove_x_labels = TRUE)
subplot_2 <- plot_smk_results(SMK_SO4_East, "SO4", "#8AC985", remove_x_labels = TRUE)
subplot_3 <- plot_smk_results(SMK_SiO2_All, "SiO2", "#CB73DD", remove_x_labels = FALSE)

combined_plot <- subplot_1 / subplot_2 / subplot_3 / subplot_4
print(combined_plot)


