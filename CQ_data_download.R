library(dataRetrieval)  
library(dplyr)          
library(lubridate)      
library(rkt)            
library(purrr)

file_path <- "/Users/u1322101/Library/CloudStorage/OneDrive-UniversityofUtah/Documents_OneDrive/Mines/Research/Writing/EarthsFuture/revisions_code/camels_name.txt"
camels_data <- read.delim(file_path, sep = ";", header = TRUE, stringsAsFactors = FALSE)
siteNumbers <- sprintf("%08d", as.numeric(camels_data$gauge_id))

parameterCodes <- list(
  Q = "00060",  # Discharge (cfs)
  Ca = "00915", Mg = "00925", Na = "00930", K = "00935",
  Cl = "00940", SO4 = "00945", SiO2 = "00955", pH = "00400", Temp = "00010")

startDate <- "1900-01-01"
endDate <- as.character(Sys.Date())
CQ_data <- vector("list", length(siteNumbers))


for (i in seq_along(siteNumbers)) {
  siteNumber <- siteNumbers[i]
  siteNumberWQP <- paste0("USGS-", siteNumber)
  cat("\nProcessing site:", siteNumber, "\n")
  
  
  temp_Q <- tryCatch({
    df <- readNWISdv(siteNumber, parameterCodes$Q, startDate, endDate)
    
    if (nrow(df) > 0) {
      discharge_col <- grep(paste0("^X_", parameterCodes$Q, "_\\d+$"), colnames(df), value = TRUE)
      
      if (length(discharge_col) > 0) {
        df <- df %>%
          mutate(Discharge_m3s = .data[[discharge_col[1]]] * 0.0283168) %>%  # Convert cfs to m³/s
          select(Date, Discharge_m3s)
      } else {
        cat("No valid discharge column found for site:", siteNumber, "\n")
        df <- NULL}
    } else {
      df <- NULL}
    df
  }, error = function(e) {
    cat("Error retrieving Q data for site:", siteNumber, "\n")
    return(NULL)  })
  
  
  solute_data_list <- list()
  
  for (solute in names(parameterCodes)[-1]) {  # Skip "Q"
    cat("Retrieving", solute, "for site:", siteNumber, "\n")
    
    temp_solute <- tryCatch({
      readWQPqw(siteNumberWQP, parameterCodes[[solute]], startDate, endDate)
    }, error = function(e) {
      cat("Error retrieving", solute, "data for site:", siteNumber, "\n")
      return(NULL)  })
    
    if (!is.null(temp_solute) && nrow(temp_solute) > 0) {
      temp_solute <- temp_solute %>%
        mutate(Date = as.Date(ActivityStartDate)) %>%
        group_by(Date) %>%
        summarize(ResultMeasureValue = mean(ResultMeasureValue, na.rm = TRUE), .groups = "drop") %>%
        rename(!!solute := ResultMeasureValue)
      
      solute_data_list[[solute]] <- temp_solute}  }
  
  
  if (!is.null(temp_Q) || length(solute_data_list) > 0) {
    temp_CQ <- if (!is.null(temp_Q)) temp_Q else tibble(Date = as.Date(character()))
    
    if (length(solute_data_list) > 0) {
      for (solute_df in solute_data_list) {
        temp_CQ <- full_join(temp_CQ, solute_df, by = "Date")} }
    
    CQ_data[[i]] <- temp_CQ
    cat("Finished site:", siteNumber, "with", nrow(temp_CQ), "rows\n")
  } else {cat("No data available for site:", siteNumber, "\n")  }}
