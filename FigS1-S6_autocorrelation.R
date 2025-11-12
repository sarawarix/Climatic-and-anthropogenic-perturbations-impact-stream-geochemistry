library(dplyr)
library(ggplot2)
library(lubridate)
library(patchwork)

library(ggplot2)
library(dplyr)
library(lubridate)
library(gridExtra)
library(grid)

df <- CQ_data[[288]] %>%
  filter(!is.na(Ca)) %>%
  mutate(Year = year(Date),
         Month = month(Date, label = TRUE, abbr = TRUE)) %>%
  filter(Year >= 2000 & Year <= 2024)

monthly_means <- df %>%
  group_by(Month, Year) %>%
  summarize(mean_Ca = mean(Ca, na.rm = TRUE), .groups = "drop")

x_limits <- range(monthly_means$Year)
y_limits <- range(monthly_means$mean_Ca)

plots <- lapply(month.abb, function(m) {
  sub <- monthly_means %>% filter(Month == m)
  ggplot(sub, aes(x = Year, y = mean_Ca)) +
    geom_line(color = "goldenrod1") +
    geom_point(color = "goldenrod1") +
    annotate("text", x = max(x_limits), y = max(y_limits), label = m,
             hjust = 1.1, vjust = 1.2, size = 3.5) +
    labs(x = NULL, y = NULL) +
    scale_x_continuous(limits = x_limits, breaks = seq(2000, 2024, 5)) +
    scale_y_continuous(limits = y_limits) +
    theme_minimal() +
    theme(
      axis.text = element_text(size = 8),
      plot.margin = margin(5, 5, 5, 5)
    )
})

grid_plot <- arrangeGrob(
  grobs = plots,
  ncol = 4,
  top = textGrob(" ", gp = gpar(fontsize = 1)),  # empty placeholder
  bottom = textGrob("Year", gp = gpar(fontsize = 14)),
  left = textGrob("Mean Ca (mg/L)", rot = 90, gp = gpar(fontsize = 14))
)

grid.newpage()
grid.draw(grid_plot)
grid.text("Monthly mean [Ca] USGS-1434025: BISCUIT BK ABOVE PIGEON BK AT FROST VALLEY NY",
          x = 0.5, y = 1.03, gp = gpar(fontsize = 13, fontface = "bold"))



par(mfrow = c(3, 4), mar = c(3, 3, 2, 1), oma = c(3.5, 3.5, 3, 1))

for (m in 1:12) {
  sub <- CQ_data[[561]] %>%
    filter(!is.na(Ca)) %>%
    mutate(Year = year(Date), Month = month(Date)) %>%
    filter(Month == m, Year >= 2000 & Year <= 2024) %>%
    group_by(Year) %>%
    summarize(mean_SO4 = mean(Ca, na.rm = TRUE)) %>%
    ungroup()
  
  if (nrow(sub) > 2) {
    lm_fit <- lm(mean_SO4 ~ Year, data = sub)
    resids <- residuals(lm_fit)
    
    acf_obj <- acf(resids, plot = FALSE)
    plot(acf_obj, main = "", col = "black", lwd = 1, ylim = c(-1, 1))
    abline(h = c(-1.96, 1.96) / sqrt(length(resids)), col = "steelblue3", lty = 2)
    
    usr <- par("usr")
    text(x = usr[2] - 1, y = usr[4] - 0.05, labels = month.abb[m],
         adj = c(1, 1), font = 2, cex = 1.6)
  }
}

mtext("Lag", side = 1, outer = TRUE, line = 0.1, cex = 1.2)
mtext("Autocorrelation", side = 2, outer = TRUE, line = 0.1, cex = 1.2)
mtext("Autocorrelation function results at USGS-1434025: BISCUIT BK ABOVE PIGEON BK AT FROST VALLEY NY",
      side = 3, outer = TRUE, line = -0.1, cex = 1.0, font = 2)

mtext("Lag", side = 1, outer = TRUE, line = 0.1, cex = 1.2)
mtext("Autocorrelation", side = 2, outer = TRUE, line = 0.1, cex = 1.2)
mtext("Autocorrelation function results at USGS-5056000: SHEYENNE RIVER NR WARWICK, ND",
      side = 3, outer = TRUE, line = -0.1, cex = 1., font = 2)

mtext("Autocorrelation function results at USGS-1434025: BISCUIT BK ABOVE PIGEON BK AT FROST VALLEY NY",
      side = 3, outer = TRUE, line = -0.1, cex = 1., font = 2)


