# ------------------------------------------------------------
# Sri Lanka: FDI net inflows (BoP, current US$) - World Bank WDI
# Run from the folder that holds the CSVs (your `pwd` folder),
# or set the path with setwd() below.
# ------------------------------------------------------------

# install.packages(c("readr", "dplyr", "tidyr", "ggplot2", "scales"))  # first time only
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

project_dir <- "/Users/rashmikadiniduthathsara/Research/Final_sources/04_FDI_Data/World_Bank_FDI_Current_USD"
setwd(project_dir)

data_file <- "API_LKA_BX.KLT.DINV.CD.WD_EN_csv_v2_186658.csv"
stopifnot("Data file not found - check project_dir above" = file.exists(data_file))

# Graphs are saved here (created if it doesn't exist yet)
out_dir <- "output"
dir.create(out_dir, showWarnings = FALSE)

# ---- 1. Load -------------------------------------------------
# World Bank files have 4 lines of header junk before the real header
raw <- read_csv(data_file, skip = 4, col_types = cols(.default = "c"),
                show_col_types = FALSE)

fdi <- raw |>
  select(-starts_with("...")) |>                       # drop empty trailing column
  pivot_longer(cols = matches("^[0-9]{4}$"),
               names_to = "year", values_to = "fdi_usd_mn") |>
  mutate(year = as.integer(year),
         fdi_usd_mn = as.numeric(fdi_usd_mn) / 1e6) |>
  filter(!is.na(fdi_usd_mn))

indicator <- unique(fdi$`Indicator Name`)
avg_fdi   <- mean(fdi$fdi_usd_mn)

# ---- 2. Line chart with key events ---------------------------
events <- tibble(
  year  = c(1977, 1983, 2009, 2020, 2022),
  label = c("1977\nEconomic\nliberalisation", "1983\nCivil war\nbegins",
            "2009\nCivil war\nends", "2020\nCOVID-19", "2022\nEconomic\ncrisis")
) |>
  left_join(fdi |> select(year, fdi_usd_mn), by = "year")

p_line <- ggplot(fdi, aes(year, fdi_usd_mn)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_hline(yintercept = avg_fdi, linetype = "dashed", colour = "firebrick") +
  geom_area(fill = "#2c7fb8", alpha = 0.15) +
  geom_line(colour = "#2c7fb8", linewidth = 1) +
  geom_point(colour = "#2c7fb8", size = 1.6) +
  geom_point(data = events, colour = "firebrick", size = 3) +
  geom_text(data = events, aes(label = label), vjust = -0.6,
            size = 3, lineheight = 0.9, colour = "grey20") +
  annotate("text", x = min(fdi$year), y = avg_fdi, vjust = -0.6, hjust = 0,
           size = 3.3, colour = "firebrick",
           label = sprintf("Average: US$%.0f million per year", avg_fdi)) +
  scale_x_continuous(breaks = seq(1970, 2025, 5)) +
  scale_y_continuous(labels = label_number(big.mark = ","),
                     expand = expansion(mult = c(0.05, 0.25))) +
  labs(title = "Sri Lanka: Foreign Direct Investment, Net Inflows (current US$)",
       subtitle = "US$ million, balance of payments, 1970-2025",
       x = NULL, y = "US$ million",
       caption = "Source: World Bank, World Development Indicators (BX.KLT.DINV.CD.WD)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())

print(p_line)
ggsave(file.path(out_dir, "fdi_usd_sri_lanka_timeseries.png"), p_line, width = 11, height = 6, dpi = 300, bg = "white")

# ---- 3. Decade averages --------------------------------------
decades <- fdi |>
  mutate(decade = paste0(floor(year / 10) * 10, "s")) |>
  group_by(decade) |>
  summarise(avg = mean(fdi_usd_mn), n_years = n(), .groups = "drop")

p_bar <- ggplot(decades, aes(decade, avg)) +
  geom_col(fill = "#2c7fb8", width = 0.7) +
  geom_text(aes(label = sprintf("%s", comma(avg, accuracy = 1))), vjust = -0.5, size = 3.8) +
  scale_y_continuous(labels = label_number(big.mark = ","),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Sri Lanka: Average FDI Net Inflows by Decade",
       subtitle = "Average annual net inflow, US$ million (2020s covers 2020-2025 only)",
       x = NULL, y = "Average US$ million per year",
       caption = "Source: World Bank, World Development Indicators") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.major.x = element_blank())

print(p_bar)
ggsave(file.path(out_dir, "fdi_usd_sri_lanka_decades.png"), p_bar, width = 8, height = 5.5, dpi = 300, bg = "white")

# ---- 4. Quick summary in the console -------------------------
cat("\nPeak year:  ", fdi$year[which.max(fdi$fdi_usd_mn)],
    sprintf("(US$%s million)", comma(max(fdi$fdi_usd_mn), accuracy = 1)), "\n")
cat("Lowest year:", fdi$year[which.min(fdi$fdi_usd_mn)],
    sprintf("(US$%s million)", comma(min(fdi$fdi_usd_mn), accuracy = 1)), "\n")