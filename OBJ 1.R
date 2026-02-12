# Purpose: Data cleaning, full descriptive statistics, and visualization 

library(dplyr)
library(ggplot2)
library(forcats)
library(scales)
library(treemapify)
library(readr)
library(tidyr)

# 1. Load and Clean Data
data_cars <- read_csv("C:/Users/Azzah Syafaruddin/OneDrive - Universiti Kebangsaan Malaysia/FYP2/updated_dataset.csv")

# Filter out missing and SCALE PRICE
data_cars <- data_cars %>% 
  filter(!is.na(reserveprice)) %>%
  mutate(reserveprice = reserveprice / 1000) 

# Create 'car_age' column
if (!"car_age" %in% names(data_cars) && "manufacturing_year" %in% names(data_cars)) {
  current_year <- as.numeric(format(Sys.Date(), "%Y"))
  data_cars <- data_cars %>% mutate(car_age = current_year - manufacturing_year)
}

# Create 'brand_price_label'
if (!"brand_price_label" %in% names(data_cars)) {
  brand_tiers <- data_cars %>%
    group_by(car_brand) %>%
    summarise(avg_p = mean(reserveprice, na.rm = TRUE), .groups = 'drop') %>%
    mutate(
      brand_price_label = case_when(
        avg_p >= quantile(avg_p, 0.66) ~ "Tinggi",
        avg_p >= quantile(avg_p, 0.33) ~ "Sederhana",
        TRUE ~ "Rendah"
      )
    ) %>%
    select(car_brand, brand_price_label)
  
  data_cars <- data_cars %>% left_join(brand_tiers, by = "car_brand")
}

# 2. Table 4.3: Descriptive Statistics 
deskriptif_stats <- data_cars %>%
  summarise(
    `Bilangan pemerhatian` = n(),
    `Harga minimum (RM)` = min(reserveprice),
    `Kuartil pertama, Q1 (RM)` = quantile(reserveprice, 0.25),
    `Median (RM)` = median(reserveprice),
    `Purata (RM)` = mean(reserveprice),
    `Kuartil ketiga, Q3 (RM)` = quantile(reserveprice, 0.75),
    `Harga maksimum (RM)` = max(reserveprice),
    `Sisihan piawai (RM)` = sd(reserveprice)
  ) %>%
  pivot_longer(cols = everything(), names_to = "Statistik", values_to = "Nilai") %>%
  mutate(Nilai = comma(round(Nilai, 0)))

print("--- Jadual 4.3: Statistik Deskriptif Harga Rizab ---")
print(as.data.frame(deskriptif_stats))

# 3. Table 4.2: Categorical Variable Analysis
kira_statistik_kategori <- function(data, col_name, top_n_val = 0) {
  df_count <- data %>%
    group_by(across(all_of(col_name))) %>%
    summarise(Kekerapan = n(), .groups = 'drop') %>%
    rename(Kategori = 1) %>%
    mutate(Kategori = as.character(Kategori)) %>%
    arrange(desc(Kekerapan))
  
  if (top_n_val > 0 && nrow(df_count) > top_n_val) {
    top_items <- df_count %>% slice_head(n = top_n_val)
    baki_baris <- nrow(df_count) - top_n_val
    others <- df_count %>% 
      slice_tail(n = baki_baris) %>%
      summarise(Kategori = "Lain-lain", Kekerapan = sum(Kekerapan))
    df_count <- bind_rows(top_items, others)
  }
  
  total_obs <- sum(df_count$Kekerapan)
  df_final <- df_count %>%
    mutate(`Peratusan (%)` = round((Kekerapan / total_obs) * 100, 2)) %>%
    select(Kategori, Kekerapan, `Peratusan (%)`)
  
  print(paste("--- Analisis Kategori:", col_name, "---"))
  print(as.data.frame(df_final), row.names = FALSE)
}

# Run all categories
kira_statistik_kategori(data_cars, "car_brand", top_n_val = 15)
kira_statistik_kategori(data_cars, "car_model", top_n_val = 15)
kira_statistik_kategori(data_cars, "car_variant", top_n_val = 15)
kira_statistik_kategori(data_cars, "car_transmission", top_n_val = 0)
kira_statistik_kategori(data_cars, "car_type", top_n_val = 0)

# 4. Figure 4.1: Histogram
ggplot(data_cars, aes(x = reserveprice)) +
  geom_histogram(bins = 30, fill = "#4682B4", colour = "black", alpha = 0.8) +
  labs(title = "Taburan Harga Rizab Kereta Import Terpakai", x = "Harga rizab (RM)", y = "Kekerapan") +
  scale_x_continuous(labels = comma) +
  theme_minimal()

# 5. Figure 4.4: Scatter Plot
if("car_age" %in% names(data_cars)) {
  ggplot(data_cars, aes(x = car_age, y = reserveprice)) +
    geom_point(alpha = 0.4, size = 1, color = "darkslategrey") +
    geom_smooth(method = "lm", color = "red", se = FALSE) +
    labs(title = "Hubungan Umur Kenderaan dengan Harga Rizab", x = "Umur kenderaan (tahun)", y = "Harga rizab (RM)") +
    scale_y_continuous(labels = comma) +
    theme_minimal()
}

# 6. Figure 4.2: Boxplot (Brand)
top_brands <- data_cars %>% count(car_brand) %>% top_n(25, wt = n) %>% pull(car_brand)
data_top_brands <- data_cars %>% filter(car_brand %in% top_brands)

ggplot(data_top_brands, aes(x = fct_reorder(car_brand, reserveprice, median), y = reserveprice)) +
  geom_boxplot(fill = "lightgreen", outlier.size = 1, alpha = 0.7) +
  coord_flip() +
  labs(title = "Taburan Harga Rizab Kereta Import Terpakai Mengikut Jenama", x = "Jenama kereta", y = "Harga rizab (RM)") +
  scale_y_continuous(labels = comma) +
  theme_minimal()

# 7. Figure 4.3: Boxplot (Car Type)
ggplot(data_cars %>% filter(!is.na(car_type)), aes(x = car_type, y = reserveprice)) +
  geom_boxplot(fill = "lightblue", outlier.size = 1) +
  labs(title = "Perbandingan Harga Rizab Mengikut Jenis Kereta", x = "Jenis Kereta", y = "Harga Rizab (RM)") +
  scale_y_continuous(labels = comma) +
  theme_minimal()

# 8. Figure 4.5: Treemap
treemap_data <- data_cars %>%
  group_by(car_brand) %>%
  summarise(Bilangan = n(), Purata_Harga = mean(reserveprice, na.rm = TRUE), .groups = 'drop') %>%
  mutate(Label_Penuh = paste0(car_brand, "\n(", Bilangan, " unit)"))

ggplot(treemap_data, aes(area = Bilangan, fill = Purata_Harga, label = Label_Penuh)) +
  geom_treemap(colour = "white", size = 1.5) +
  geom_treemap_text(colour = "white", place = "centre", grow = TRUE, reflow = TRUE) +
  scale_fill_gradient(low = "#6baed6", high = "#08306b", name = "Purata (RM)", labels = comma) +
  labs(title = "Carta Peta Bersarang Jenama Kereta", subtitle = "Saiz = Bilangan unit, Warna = Purata Harga (RM)") +
  theme_minimal()

# 9. Top 25 Brands Table
jadual_jenama <- data_cars %>%
  group_by(car_brand) %>%
  summarise(
    `Bilangan kereta` = n(),
    `Purata harga rizab (RM)` = mean(reserveprice, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(`Bilangan kereta`)) %>%
  mutate(`Purata harga rizab (RM)` = comma(round(`Purata harga rizab (RM)`, 2))) %>%
  head(25)

print("--- Jadual 25 Jenama Teratas ---")
print(as.data.frame(jadual_jenama))
