#smk calculation

options(future.globals.maxSize = 2 * 1024^3)  # Increase limit to 2 GB, use caution

library(dplyr)
library(lubridate)
library(rkt)
library(future.apply)

seasonal_mann_kendall <- function(df, variable_name, min_obs = 30, min_years = 20) {
  df <- df %>% filter(!is.na(.data[[variable_name]]))
  
  if (nrow(df) < min_obs) return(NA)
  
  start_year <- min(year(df$Date))
  end_year <- max(year(df$Date))
  
  if ((end_year - start_year) < min_years) return(NA)
  
  df <- df %>%
    mutate(
      year_numeric = year(Date) + yday(Date) / 365.25,
      season = month(Date) )
  
  smk_result <- tryCatch(
    rkt::rkt(date = df$year_numeric, 
             y = df[[variable_name]], 
             block = df$season, 
             rep = "a", 
             correct = TRUE),
    error = function(e) NA)
  
  return(smk_result)}

SMK_results_2000 <- future_lapply(seq_along(CQ_data), function(i) {
  cat("Processing watershed:", i, "\n")
  df <- CQ_data[[i]]
  if (is.null(df)) return(NULL)
  
  # Filter for dates from 2000 onward
  df <- df %>% filter(year(Date) >= 2000)
  if (nrow(df) == 0) return(NULL)
  
  solutes <- setdiff(names(df), "Date")  
  
  results <- lapply(solutes, function(solute) {
    cat("Testing", solute, "\n")
    seasonal_mann_kendall(df, solute)
  })
  names(results) <- solutes
  return(results)
}, future.seed = TRUE)



variables <- c("Discharge_m3s", "Ca", "Mg", "Na", "K", "SO4", "Cl", "SiO2", "Temp")

tau_2000_matrix <- do.call(rbind, lapply(SMK_results_2000, function(site) {
  sapply(variables, function(var) {
    if (!is.null(site[[var]]) && "tau" %in% names(site[[var]])) {
      return(site[[var]]$tau)} else {return(NA)}})}))

tau_2000_df <- as.data.frame(tau_2000_matrix)
tau_2000_df$Ecoregion <- camels_topo_sf$NA_L1CODE.x