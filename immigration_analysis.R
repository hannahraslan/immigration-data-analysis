# Immigration Data Analysis Project
# Focus: US Border Patrol Apprehensions
# Data Source: US Customs and Border Protection (Real Data)

# Load required libraries
library(ggplot2)
library(dplyr)
library(readr)

# Load real CBP data
cat("Loading real CBP data...\n")
border_data <- read_csv("Immigration_Analysis/southwest_land_border_encounters.csv")

# Clean and prepare the data
cat("Processing real CBP data...\n")

# Remove the total row and prepare data for analysis
monthly_data <- border_data %>%
  filter(Month != "Total")

# Create month names for better readability
monthly_data$Month_Name <- c("October", "November", "December", "January", 
                            "February", "March", "April", "May", "June", "July")

# Print data summary
cat("=== IMMIGRATION DATA ANALYSIS PROJECT ===\n")
cat("Data Source: US Border Patrol Apprehensions (REAL CBP DATA)\n")
cat("Time Period: FY2025 (October 2024 - July 2025)\n")
cat("Total Monthly Records:", nrow(monthly_data), "\n")
cat("Total Encounters:", format(sum(monthly_data$FYTD_Total), big.mark = ","), "\n\n")

cat("Dataset Overview:\n")
print(head(monthly_data, 5))
cat("\n")

# 1. TREND ANALYSIS - Monthly Encounters Over Time
cat("1. TREND ANALYSIS\n")
cat("================\n")

# Create simple monthly trend data
monthly_trend <- monthly_data %>%
  select(Month_Name, FYTD_Total)

print(monthly_trend)

# Create trend visualization
p1 <- ggplot(monthly_trend, aes(x = Month_Name, y = FYTD_Total, group = 1)) +
  geom_line(color = "#2E86AB", linewidth = 1.5) +
  geom_point(color = "#A23B72", size = 3) +
  labs(title = "US Border Encounters by Month (FY2025)",
       subtitle = "Total encounters at US-Mexico border by month",
       x = "Month",
       y = "Total Encounters",
       caption = "Source: US Customs and Border Protection") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

print(p1)

# 2. COMPONENT COMPARISON ANALYSIS
cat("\n2. COMPONENT COMPARISON ANALYSIS\n")
cat("================================\n")

# Create simple component comparison data
component_data <- monthly_data %>%
  select(Month_Name, OFO_Total, USBP_Total)

print(component_data)

# Create component comparison visualization
p2 <- ggplot(monthly_data, aes(x = Month_Name)) +
  geom_col(aes(y = OFO_Total, fill = "Office of Field Operations"), alpha = 0.8) +
  geom_col(aes(y = USBP_Total, fill = "U.S. Border Patrol"), alpha = 0.8) +
  scale_fill_manual(values = c("Office of Field Operations" = "#F18F01", 
                              "U.S. Border Patrol" = "#2E86AB")) +
  labs(title = "Border Encounters by Component (FY2025)",
       subtitle = "Office of Field Operations vs U.S. Border Patrol",
       x = "Month",
       y = "Total Encounters",
       fill = "Component",
       caption = "Source: US Customs and Border Protection") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

print(p2)

# 3. DEMOGRAPHIC BREAKDOWN
cat("\n3. DEMOGRAPHIC BREAKDOWN\n")
cat("========================\n")

# Create simple demographic breakdown
demographics <- data.frame(
  Category = c("Single Adults", "FMUA", "Accompanied Minors", "UAC"),
  Count = c(
    sum(monthly_data$`OFO_Single Adults`) + sum(monthly_data$`USBP_Single Adults`),
    sum(monthly_data$OFO_FMUA) + sum(monthly_data$USBP_FMUA),
    sum(monthly_data$`OFO_Accompanied Minors`),
    sum(monthly_data$OFO_UAC) + sum(monthly_data$USBP_UAC)
  )
)

# Calculate percentages
demographics$Percentage <- round(demographics$Count / sum(demographics$Count) * 100, 1)

print(demographics)

# Create demographic visualization
p3 <- ggplot(demographics, aes(x = Category, y = Count, fill = Category)) +
  geom_col(alpha = 0.8) +
  scale_fill_manual(values = c("#2E86AB", "#A23B72", "#F18F01", "#8B5A2B")) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
  geom_text(aes(label = paste0(format(Count, big.mark = ","), "\n(", Percentage, "%)")), 
            vjust = -0.5, size = 3) +
  labs(title = "Border Encounters by Demographics (FY2025)",
       subtitle = "Breakdown of encounters by demographic category",
       x = "Demographic Category",
       y = "Total Encounters",
       caption = "Source: US Customs and Border Protection") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

print(p3)

# 4. MONTHLY PEAK ANALYSIS
cat("\n4. MONTHLY PEAK ANALYSIS\n")
cat("========================\n")

# Find peak months
peak_analysis <- monthly_data %>%
  select(Month_Name, FYTD_Total) %>%
  arrange(desc(FYTD_Total))

print(peak_analysis)

# Create peak analysis visualization
p4 <- ggplot(monthly_data, aes(x = Month_Name, y = FYTD_Total)) +
  geom_col(fill = "#C73E1D", alpha = 0.8) +
  geom_text(aes(label = format(FYTD_Total, big.mark = ",")), 
            vjust = -0.5, size = 3) +
  labs(title = "Monthly Border Encounter Peaks (FY2025)",
       subtitle = "Total encounters by month showing seasonal patterns",
       x = "Month",
       y = "Total Encounters",
       caption = "Source: US Customs and Border Protection") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

print(p4)

# 5. COMPONENT TOTALS ANALYSIS
cat("\n5. COMPONENT TOTALS ANALYSIS\n")
cat("============================\n")

# Calculate component totals
component_totals <- data.frame(
  Component = c("Office of Field Operations", "U.S. Border Patrol"),
  Total_Encounters = c(sum(monthly_data$OFO_Total), sum(monthly_data$USBP_Total))
)

print(component_totals)

# Create component totals visualization
p5 <- ggplot(component_totals, aes(x = Component, y = Total_Encounters, fill = Component)) +
  geom_col(alpha = 0.8) +
  scale_fill_manual(values = c("#8B5A2B", "#2E86AB")) +
  geom_text(aes(label = format(Total_Encounters, big.mark = ",")), 
            vjust = -0.5, size = 4) +
  labs(title = "Total Encounters by Component (FY2025)",
       subtitle = "Office of Field Operations vs U.S. Border Patrol",
       x = "Component",
       y = "Total Encounters",
       caption = "Source: US Customs and Border Protection") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

print(p5)

# 6. SAVE PLOTS FOR GITHUB
cat("\n6. SAVING PLOTS FOR GITHUB\n")
cat("==========================\n")

# Create plots directory if it doesn't exist
if (!dir.exists("Immigration_Analysis/plots")) {
  dir.create("Immigration_Analysis/plots")
}

# Save high-quality plots
ggsave("Immigration_Analysis/plots/monthly_trends.png", p1, width = 10, height = 6, dpi = 300)
ggsave("Immigration_Analysis/plots/component_comparison.png", p2, width = 10, height = 6, dpi = 300)
ggsave("Immigration_Analysis/plots/demographic_breakdown.png", p3, width = 10, height = 6, dpi = 300)
ggsave("Immigration_Analysis/plots/monthly_peaks.png", p4, width = 10, height = 6, dpi = 300)
ggsave("Immigration_Analysis/plots/component_totals.png", p5, width = 10, height = 6, dpi = 300)

cat("Plots saved to 'Immigration_Analysis/plots/' directory\n")

# 7. KEY INSIGHTS
cat("\n7. KEY INSIGHTS\n")
cat("==============\n")

# Calculate key statistics
peak_month <- monthly_data$Month_Name[which.max(monthly_data$FYTD_Total)]
peak_encounters <- max(monthly_data$FYTD_Total)
lowest_month <- monthly_data$Month_Name[which.min(monthly_data$FYTD_Total)]
lowest_encounters <- min(monthly_data$FYTD_Total)

# Get top demographic category
top_demographic <- demographics$Category[which.max(demographics$Count)]
top_demographic_count <- max(demographics$Count)

# Get component comparison
ofo_total <- sum(monthly_data$OFO_Total)
usbp_total <- sum(monthly_data$USBP_Total)
total_encounters <- sum(monthly_data$FYTD_Total)

cat("• Peak month:", peak_month, "with", format(peak_encounters, big.mark = ","), "encounters\n")
cat("• Lowest month:", lowest_month, "with", format(lowest_encounters, big.mark = ","), "encounters\n")
cat("• Largest demographic group:", top_demographic, "with", 
    format(top_demographic_count, big.mark = ","), "encounters\n")
cat("• Office of Field Operations:", format(ofo_total, big.mark = ","), "encounters (", 
    round(ofo_total/total_encounters*100, 1), "%)\n")
cat("• U.S. Border Patrol:", format(usbp_total, big.mark = ","), "encounters (", 
    round(usbp_total/total_encounters*100, 1), "%)\n")

# Calculate seasonal pattern
oct_to_jan <- sum(monthly_data$FYTD_Total[1:4])  # Oct, Nov, Dec, Jan
feb_to_jul <- sum(monthly_data$FYTD_Total[5:10]) # Feb through Jul
seasonal_ratio <- oct_to_jan / feb_to_jul

cat("• Seasonal pattern: First 4 months had", round(seasonal_ratio, 1), "x more encounters than remaining months\n")

cat("\n=== ANALYSIS COMPLETE ===\n")
cat("This analysis uses REAL CBP data from FY2025 to demonstrate key patterns in US border encounters\n")
cat("that would be valuable for immigration policy discussions and\n")
cat("journalism reporting on border security trends.\n")