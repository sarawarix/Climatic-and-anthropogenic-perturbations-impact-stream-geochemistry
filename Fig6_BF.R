library(dplyr)
library(ggplot2)

compute_tau_BF <- function(ecoregions) {
  valid_indices <- which(unlist(tau_2000_df$Ecoregion) %in% ecoregions)
  valid_indices <- as.integer(valid_indices[valid_indices %in% seq_along(CQ_data)])
  
  all_results <- list()
  
  for (center_year in start_year:end_year) {
    window_start <- center_year - window_offset
    window_end   <- center_year + window_offset
    
    year_results <- lapply(valid_indices, function(i) {
      df <- CQ_data[[i]]
      site_no <- attr(df, "siteInfo")$site_no
      ecoregion <- tau_2000_df$Ecoregion[i]
      if (is.null(df) || is.null(df$Date) || !"Cl" %in% names(df) || !"Discharge_m3s" %in% names(df)) return(NULL)
      
      df_win <- df %>%
        filter(lubridate::year(Date) >= window_start & lubridate::year(Date) <= window_end) %>%
        select(Date, Cl, Discharge_m3s) %>%
        filter(!is.na(Cl) & !is.na(Discharge_m3s))
      
      if (nrow(df_win) < min_obs) return(NULL)
      
      min_cl <- quantile(df_win$Cl, probs = 0.01, na.rm = TRUE)
      max_cl <- quantile(df_win$Cl, probs = 0.99, na.rm = TRUE)
      
      df_win <- df_win %>%
        mutate(Q_bf = Discharge_m3s * ((Cl - min_cl) / (max_cl - min_cl)),
               bf_f = (Q_bf / Discharge_m3s) * 100)
      
      tau_C  <- seasonal_mann_kendall(df_win, "Cl", min_obs, min_years)
      tau_Q  <- seasonal_mann_kendall(df_win, "Discharge_m3s", min_obs, min_years)
      tau_BF <- seasonal_mann_kendall(df_win, "bf_f", min_obs, min_years)
      
      if (is.na(tau_C) & is.na(tau_Q) & is.na(tau_BF)) return(NULL)
      
      return(data.frame(Year = center_year,
                        Site_no = site_no,
                        Tau_C = tau_C,
                        Tau_Q = tau_Q,
                        Tau_BF = tau_BF,
                        Ecoregion = ecoregion,
                        stringsAsFactors = FALSE))})
    
    all_results[[as.character(center_year)]] <- do.call(rbind, year_results)}
  
  all_results_df <- do.call(rbind, all_results)
  if (is.null(all_results_df)) {
    all_results_df <- data.frame(Year = numeric(),
                                 Site_no = character(),
                                 Tau_C = numeric(),
                                 Tau_Q = numeric(),
                                 Tau_BF = numeric(),
                                 Ecoregion = character(),
                                 stringsAsFactors = FALSE)
  }
  
  summary_df <- all_results_df %>%
    group_by(Year) %>%
    summarise(
      N_sites = n(),
      mean_tau_C = mean(Tau_C, na.rm = TRUE),
      mean_tau_Q = mean(Tau_Q, na.rm = TRUE),
      mean_tau_BF = mean(Tau_BF, na.rm = TRUE))
  
  return(list(full_data = all_results_df, summary = summary_df))}

BF_NW <- compute_tau_BF(c(6, 10, 13, 7))
SO4_NW <- compute_tau_CQ_details("SO4", c(6, 10, 13, 7))

compare_df <- left_join(
  BF_NW$full_data %>% select(Year, Site_no, Tau_BF),
  SO4_NW$full_data %>% select(Year, Site_no, Tau_C_SO4 = Tau_C, Tau_Q_SO4 = Tau_Q),
  by = c("Year", "Site_no"))

ggplot(compare_df, aes(x = Tau_BF, y = Tau_C_SO4)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
  labs(x = expression(tau[BF~(Cl)]), 
       y = expression(tau[C~(SO[4])]),
       title = "SO4 Tau_C vs Cl-Based Baseflow Tau") +
  theme_minimal()


df_summary <- compare_df %>%
  group_by(Year) %>%
  summarise(
    mean_tau_C = mean(Tau_C_SO4, na.rm = TRUE),
    q25_C = quantile(Tau_C_SO4, 0.25, na.rm = TRUE),
    q75_C = quantile(Tau_C_SO4, 0.75, na.rm = TRUE),
    mean_tau_BF = mean(Tau_BF, na.rm = TRUE),
    q25_BF = quantile(Tau_BF, 0.25, na.rm = TRUE),
    q75_BF = quantile(Tau_BF, 0.75, na.rm = TRUE))


ggplot() +
  geom_ribbon(data = df_summary, aes(x = Year, ymin = q25_BF, ymax = q75_BF), 
              fill = "orange", alpha = 0.3) +
  geom_line(data = df_summary, aes(x = Year, y = mean_tau_BF), 
            color = "orange", size = 1) +
  
  geom_ribbon(data = df_summary, aes(x = Year, ymin = q25_C, ymax = q75_C), 
              fill = "cornflowerblue", alpha = 0.4) +
  geom_line(data = df_summary, aes(x = Year, y = mean_tau_C), 
            color = "cornflowerblue", size = 1) +
  
  theme_minimal() +
  labs(x = "Year", y = expression(tau), title = "SO4: Tau_C and Tau_Baseflow Over Time")


df_filtered <- compare_df %>%
  filter(Year >= 1970, Year <= 2020)


ggplot(df_filtered, aes(x = Tau_BF, y = Tau_C_SO4, color = Year)) +
  geom_point(alpha = 0.8, size = 1.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40") +
  scale_color_viridis_c(limits = c(1970, 2020)) +
  theme_minimal() +
  labs(
    x = expression(tau[Baseflow]),   y = expression(tau[SO[4]]), color = "Year")

df_summary <- compare_df %>%
  filter(Year >= 1970, Year <= 2020) %>%
  group_by(Year) %>%
  summarise(
    mean_tau_BF = mean(Tau_BF, na.rm = TRUE),
    mean_tau_C_SO4 = mean(Tau_C_SO4, na.rm = TRUE),
    .groups = "drop")

ggplot(df_summary, aes(x = mean_tau_BF, y = mean_tau_C_SO4, color = Year)) +
  geom_point(size = 3.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40") +
  scale_color_viridis_c(limits = c(1970, 2020)) +
  theme_minimal() +
  labs(
    x = expression(mean~tau[Baseflow]),
    y = expression(mean~tau[SO[4]]),)


