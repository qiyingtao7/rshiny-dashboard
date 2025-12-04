# === Required Libraries ===
library(dplyr)
library(tidyr)
library(readr)
library(httr)
library(lubridate)
library(ggplot2)
library(scales)


# === Download Most Recent Indicator CSV ===
update_indicator_input_csv <- function(
    base_url = "https://www.census.gov/econ_index/archive_data/",
    max_days_back = 10
) {
  current_date <- Sys.Date()
  
  for (i in 0:max_days_back) {
    attempt_date <- current_date - days(i)
    date_str <- format(attempt_date, "%Y%m%d")
    file_name <- paste0("Indicator_Input_Values_", date_str, ".csv")
    file_url <- paste0(base_url, file_name)
    
    response <- try(GET(file_url), silent = TRUE)
    
    if (!inherits(response, "try-error") && response$status_code == 200) {
      message("✅ Found and loaded file: ", file_name)
      return(read_csv(content(response, as = "raw")))
    }
  }
  
  stop("❌ No file found in the last ", max_days_back, " days.")
}

# === Load Most Recent Input CSV ===
indicator_input_df <- update_indicator_input_csv()

# === Load PCA Weights ===
weights_df <- read_csv("Weights.csv")
pca_column <- names(weights_df)[ncol(weights_df)]
pca_weights <- setNames(weights_df[[pca_column]], weights_df$Series)

# === Series Abbreviation Map ===
unique_series_map <- c(
  "Business Applications" = "BusinessApplications",
  "Total Construction Spending" = "ConstructionSpending",
  "New Orders for Durable Goods" = "DurableGoodsNewOrders",
  "Exports of Goods and Services" = "InternationalTrade_Exports",
  "Imports of Goods and Services" = "InternationalTrade_Imports",
  "Manufacturing Inventories" = "ManuInventories",
  "Manufacturing Value of New Orders" = "ManuNewOrders",
  "New Single-Family Houses for Sale" = "NewHomesForSale",
  "New Single-Family Houses Sold" = "NewHomesSold",
  "Housing Units Authorized in Permit-Issuing Places" = "ResConstPermits",
  "Housing Units Completed" = "ResConstUnitsCompleted",
  "Housing Units Started" = "ResConstUnitsStarted",
  "Retail Inventories" = "RetailInventories",
  "Retail Trade and Food Services Sales" = "SalesForRetailAndFood",
  "Wholesale Trade Inventories" = "WholesaleInventories"
)

# === Sector Map & Colors ===
sector_map <- c(
  "BusinessApplications" = "Business Formations",
  "ConstructionSpending" = "Construction",
  "DurableGoodsNewOrders" = "Manufacturing",
  "InternationalTrade_Exports" = "International Trade",
  "InternationalTrade_Imports" = "International Trade",
  "ManuInventories" = "Manufacturing",
  "ManuNewOrders" = "Manufacturing",
  "NewHomesForSale" = "Construction",
  "NewHomesSold" = "Construction",
  "ResConstPermits" = "Construction",
  "ResConstUnitsCompleted" = "Construction",
  "ResConstUnitsStarted" = "Construction",
  "RetailInventories" = "Retail",
  "SalesForRetailAndFood" = "Retail",
  "WholesaleInventories" = "Wholesale"
)

indicator_units <- c(
  "BusinessApplications" = "Units",
  "InternationalTrade_Exports" = "Millions of Dollars",
  "InternationalTrade_Imports" = "Millions of Dollars",
  "ResConstPermits" = "Thousands of Units",
  "ResConstUnitsCompleted" = "Thousands of Units",
  "ResConstUnitsStarted" = "Thousands of Units",
  "ManuInventories" = "Millions of Dollars",
  "ManuNewOrders" = "Millions of Dollars",
  "DurableGoodsNewOrders" = "Millions of Dollars",
  "NewHomesForSale" = "Thousands of Units",
  "NewHomesSold" = "Thousands of Units",
  "SalesForRetailAndFood" = "Millions of Dollars",
  "RetailInventories" = "Millions of Dollars",
  "ConstructionSpending" = "Millions of Dollars",
  "WholesaleInventories" = "Millions of Dollars"
)

sector_colors <- c(
  "Manufacturing" = "#18324e",
  "International Trade" = "#406cb44d",
  "Retail" = "#d0c088",
  "Wholesale" = "#5e9f4b",
  "Construction" = "#a58bc2",
  "Business Formations" = "#cc8888"
)

### Generate Summary Table

generate_summary_table <- function(input_data, year, month, unique_series_map, pca_weights) {
  # Create mapping table
  mapping_df <- tibble::tibble(
    data_series_id = unname(unique_series_map),
    Series = names(unique_series_map),
    Sector = sector_map[unname(unique_series_map)],
    Unit = indicator_units[unname(unique_series_map)]  # Add unit from the named vector
  ) %>% drop_na(Sector)
  
  # Long format, filter, etc...
  long_data <- input_data %>%
    pivot_longer(cols = -c(Year, Month), names_to = "data_series_id", values_to = "value") %>%
    arrange(data_series_id, Year, Month) %>%
    semi_join(mapping_df, by = "data_series_id")
  
  long_data <- long_data %>%
    group_by(data_series_id) %>%
    mutate(percent_change = (value - lag(value)) / lag(value)) %>%
    ungroup()
  
  filtered_data <- long_data %>%
    filter(Year == year, Month == match(month, month.name))
  
  final_table <- filtered_data %>%
    left_join(mapping_df, by = "data_series_id") %>%
    mutate(
      `Month-to-Month % Change` = round(percent_change * 100, 2),
      `PCA Weight` = round(pca_weights[data_series_id], 2),
      ContributionScore = round(percent_change * pca_weights[data_series_id], 4)
    ) %>%
    select(Series, `Month-to-Month % Change`, `PCA Weight`, ContributionScore, Unit, Sector) %>%
    arrange(Series)
  
  return(final_table)
}


library(DT)        
# Test Output
summary_table <- generate_summary_table(
  input_data = indicator_input_df,
  year = 2025,
  month = "July",
  unique_series_map = unique_series_map,
  pca_weights = pca_weights
)

DT::datatable(summary_table, rownames = FALSE)


long_data <- indicator_input_df %>%
  pivot_longer(
    cols = -c(Year, Month),
    names_to = "data_series_id",
    values_to = "value"
  ) %>%
  arrange(data_series_id, Year, Month) %>%
  group_by(data_series_id) %>%
  mutate(
    pct_change = (value - dplyr::lag(value)) / dplyr::lag(value)    # month-to-month
  ) %>%
  ungroup()

## Compute Contribution Score over all months/series ----
# ContributionScore = PCA weight * (monthly % change)
contrib_df <- long_data %>%
  mutate(
    weight = as.numeric(pca_weights[data_series_id]),
    contrib = weight * pct_change,
    abs_contrib = abs(contrib)
  ) %>%
  filter(!is.na(abs_contrib))

share_below = mean(contrib_df$abs_contrib <= 0.02, na.rm = TRUE)
med_abs = median(contrib_df$abs_contrib, na.rm = TRUE)

message(sprintf("Share of |Contribution Score| ≤ 0.02: %s", percent(share_below)))
message(sprintf("Median |Contribution Score|: %.4f", med_abs))

# histogram of |Contribution Score| with 0.02 threshold ----
contrib_hist <- ggplot(contrib_df, aes(x = abs_contrib)) +
  geom_histogram(
    bins = 60, fill = "#406cb4", alpha = 0.75, color = "white", linewidth = 0.2
  ) +
  geom_vline(xintercept = 0.02, color = "#d9534f", linewidth = 0.8) +
  annotate(
    "text", x = 0.02, y = Inf, vjust = 1.3, hjust = -0.05,
    label = "Threshold = 0.02",
    color = "#d9534f", size = 3.5
  ) +
  annotate(
    "label", x = quantile(contrib_df$abs_contrib, 0.8, na.rm = TRUE), 
    y = Inf, vjust = 1.6,
    label = paste0(percent(share_below), " of observations\nare ≤ 0.02"),
    fill = "grey95", color = "grey20", label.size = 0
  ) +
  scale_x_continuous("Absolute Contribution Score",
                     labels = number_format(accuracy = 0.01)) +
  scale_y_continuous("Count", labels = comma) +
  labs(
    title = "Distribution of Absolute Contribution Scores",
    subtitle = "Most contributions are small; 0.02 is a practical highlight threshold"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# # Print the plot
contrib_hist



