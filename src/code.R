# ============================================================
# Global inequalities in anatomy-related medical education research
# Brief scientometric correspondence
# Author: Andy A. Acosta-Monterrosa
# Search date: 12 May 2026
# Database: Scopus
# ============================================================


# ============================================================
# 1. Packages
# ============================================================

packages <- c(
  "tidyverse",
  "janitor",
  "countrycode",
  "DescTools",
  "WDI",
  "patchwork",
  "scales"
)

installed <- rownames(installed.packages())

for (pkg in packages) {
  if (!pkg %in% installed) install.packages(pkg)
}

library(tidyverse)
library(janitor)
library(countrycode)
library(DescTools)
library(WDI)
library(patchwork)
library(scales)


# ============================================================
# 2. Study metadata
# ============================================================

search_date <- "12 May 2026"
scopus_records_found <- 19817

input_file <- "C:/Users/andya/Downloads/scopus_anatomy_education.csv"

dir.create("outputs", showWarnings = FALSE)


# ============================================================
# 3. Import Scopus data
# ============================================================

scopus <- read_csv(
  input_file,
  locale = locale(encoding = "UTF-8"),
  show_col_types = FALSE
) %>%
  clean_names()

glimpse(scopus)
names(scopus)
nrow(scopus)


# ============================================================
# 4. Basic corpus cleaning
# ============================================================

required_columns <- c(
  "year",
  "publication_stage",
  "document_type",
  "eid",
  "authors_with_affiliations"
)

missing_columns <- setdiff(required_columns, names(scopus))

if (length(missing_columns) > 0) {
  stop(
    paste(
      "Missing required columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

scopus_clean <- scopus %>%
  filter(
    year > 1999,
    publication_stage == "Final",
    document_type %in% c("Article", "Review")
  ) %>%
  distinct(eid, .keep_all = TRUE)

total_docs <- nrow(scopus_clean)

total_docs

# ============================================================
# 5. Extract first-author country
# ============================================================

extract_first_author_country <- function(x) {
  if (is.na(x) || x == "") return(NA_character_)
  
  first_author_affiliation <- str_split(x, ";")[[1]][1]
  
  country_raw <- str_split(first_author_affiliation, ",")[[1]] %>%
    tail(1) %>%
    str_squish()
  
  if (country_raw == "") return(NA_character_)
  
  return(country_raw)
}

scopus_clean <- scopus_clean %>%
  mutate(
    first_author_country_raw = map_chr(
      authors_with_affiliations,
      extract_first_author_country
    )
  )


# ============================================================
# 6. Normalize country names
# ============================================================

custom_countries <- c(
  "USA" = "United States",
  "U.S.A." = "United States",
  "United States of America" = "United States",
  "UK" = "United Kingdom",
  "U.K." = "United Kingdom",
  "England" = "United Kingdom",
  "Scotland" = "United Kingdom",
  "Wales" = "United Kingdom",
  "Northern Ireland" = "United Kingdom",
  "South Korea" = "South Korea",
  "Republic of Korea" = "South Korea",
  "Russian Federation" = "Russia",
  "Türkiye" = "Turkey",
  "Viet Nam" = "Vietnam",
  "Czech Republic" = "Czechia"
)

scopus_clean <- scopus_clean %>%
  mutate(
    first_author_country_raw = recode(
      first_author_country_raw,
      !!!custom_countries
    ),
    iso3c = countrycode(
      first_author_country_raw,
      origin = "country.name",
      destination = "iso3c"
    ),
    first_author_country = countrycode(
      iso3c,
      origin = "iso3c",
      destination = "country.name"
    )
  )


# Check unrecognized countries
unrecognized_countries <- scopus_clean %>%
  filter(is.na(iso3c)) %>%
  count(first_author_country_raw, sort = TRUE)

unrecognized_countries %>%
  print(n = 50)

# ============================================================
# 7. Country productivity
# ============================================================

classified_docs <- scopus_clean %>%
  filter(!is.na(first_author_country))

documents_with_country <- nrow(classified_docs)

countries_represented <- n_distinct(classified_docs$first_author_country)

country_counts <- classified_docs %>%
  count(first_author_country, iso3c, sort = TRUE) %>%
  mutate(
    percent = 100 * n / sum(n)
  )

top10_countries <- country_counts %>%
  slice_max(n, n = 10, with_ties = FALSE) %>%
  mutate(
    rank = row_number()
  ) %>%
  select(rank, first_author_country, n, percent)

top10_countries

top10_share <- sum(top10_countries$n) / sum(country_counts$n) * 100

top10_share

# ============================================================
# 8. Gini coefficient and Lorenz curve
# Main analysis: represented countries only
# ============================================================

gini_represented_countries <- DescTools::Gini(country_counts$n)

round(gini_represented_countries, 2)


lorenz_data_represented <- country_counts %>%
  arrange(n) %>%
  mutate(
    cumulative_countries = row_number() / n(),
    cumulative_publications = cumsum(n) / sum(n)
  ) %>%
  bind_rows(
    tibble(
      first_author_country = "Start",
      iso3c = NA_character_,
      n = 0,
      percent = 0,
      cumulative_countries = 0,
      cumulative_publications = 0
    ),
    .
  )


# ============================================================
# 9. Sensitivity analysis:
# Gini including countries/territories with zero publications
# ============================================================

all_countries <- countrycode::codelist %>%
  filter(!is.na(iso3c)) %>%
  distinct(
    iso3c,
    country_name = country.name.en
  )

country_counts_full <- all_countries %>%
  left_join(
    country_counts %>% select(iso3c, n),
    by = "iso3c"
  ) %>%
  mutate(
    n = replace_na(n, 0)
  )

gini_all_countries <- DescTools::Gini(country_counts_full$n)

round(gini_all_countries, 2)

# ============================================================
# 10. World Bank income groups
# ============================================================

wb_income <- WDI::WDI_data$country %>%
  filter(!is.na(income), income != "Aggregates") %>%
  mutate(
    iso3c = countrycode(
      iso2c,
      origin = "iso2c",
      destination = "iso3c"
    )
  ) %>%
  select(
    iso3c,
    wb_country = country,
    wb_region = region,
    income_group = income
  )

classified_docs <- classified_docs %>%
  left_join(wb_income, by = "iso3c")


income_distribution <- classified_docs %>%
  count(income_group, sort = TRUE) %>%
  mutate(
    percent_all = 100 * n / sum(n)
  )

income_distribution


income_distribution_classified <- income_distribution %>%
  filter(!is.na(income_group), income_group != "Not classified") %>%
  mutate(
    percent_classified = 100 * n / sum(n)
  )

income_distribution_classified


high_income_share_classified <- income_distribution_classified %>%
  filter(income_group == "High income") %>%
  pull(percent_classified)

low_income_share_classified <- income_distribution_classified %>%
  filter(income_group == "Low income") %>%
  pull(percent_classified)

high_income_share_classified
low_income_share_classified


# Countries with missing income group
missing_income_countries <- classified_docs %>%
  filter(is.na(income_group)) %>%
  count(first_author_country, iso3c, sort = TRUE)

missing_income_countries %>%
  print(n = 50)

# ============================================================
# 11. Focus regions
# Latin America, Colombia, Africa, Southeast Asia
# ============================================================

country_regions <- countrycode::codelist %>%
  distinct(
    iso3c,
    continent,
    region
  )

classified_docs <- classified_docs %>%
  left_join(country_regions, by = "iso3c")


southeast_asia_iso3 <- c(
  "BRN", # Brunei
  "KHM", # Cambodia
  "IDN", # Indonesia
  "LAO", # Laos
  "MYS", # Malaysia
  "MMR", # Myanmar
  "PHL", # Philippines
  "SGP", # Singapore
  "THA", # Thailand
  "TLS", # Timor-Leste
  "VNM"  # Vietnam
)

focus_regions <- tibble(
  group = c(
    "Latin America and Caribbean",
    "Colombia",
    "Africa",
    "Southeast Asia"
  ),
  publications = c(
    sum(classified_docs$region == "Latin America & Caribbean", na.rm = TRUE),
    sum(classified_docs$iso3c == "COL", na.rm = TRUE),
    sum(classified_docs$continent == "Africa", na.rm = TRUE),
    sum(classified_docs$iso3c %in% southeast_asia_iso3, na.rm = TRUE)
  )
) %>%
  mutate(
    percent = 100 * publications / nrow(classified_docs)
  )

focus_regions

# ============================================================
# 12. Summary table for manuscript
# ============================================================

summary_table <- tibble(
  indicator = c(
    "Search date",
    "Scopus records found",
    "Analytical corpus after cleaning",
    "Documents with identifiable first-author country",
    "Countries represented by first-author affiliation",
    "Top 10 countries share",
    "Gini coefficient among represented countries",
    "Sensitivity Gini including zero-output country list",
    "High-income countries share among classifiable documents",
    "Low-income countries share among classifiable documents",
    "Latin America and Caribbean share",
    "Colombia share",
    "Africa share",
    "Southeast Asia share"
  ),
  result = c(
    search_date,
    comma(scopus_records_found),
    comma(total_docs),
    comma(documents_with_country),
    comma(countries_represented),
    paste0(round(top10_share, 1), "%"),
    round(gini_represented_countries, 2),
    round(gini_all_countries, 2),
    paste0(round(high_income_share_classified, 1), "%"),
    paste0(round(low_income_share_classified, 1), "%"),
    paste0(round(focus_regions$percent[focus_regions$group == "Latin America and Caribbean"], 1), "%"),
    paste0(round(focus_regions$percent[focus_regions$group == "Colombia"], 2), "%"),
    paste0(round(focus_regions$percent[focus_regions$group == "Africa"], 1), "%"),
    paste0(round(focus_regions$percent[focus_regions$group == "Southeast Asia"], 1), "%")
  )
)

summary_table

# ============================================================
# 13. Figure 1: Top 10 countries + Lorenz curve
# ============================================================

# Professional palette
col_bar_main <- "#1F4E79"      # academic blue
col_bar_light <- "#9ECAE1"     # soft blue
col_lorenz <- "#B45F06"        # muted orange/brown
col_equality <- "#6E6E6E"      # grey
col_text <- "#222222"


top10_plot_data <- top10_countries %>%
  mutate(
    first_author_country = fct_reorder(first_author_country, n),
    label = paste0(comma(n), " (", round(percent, 1), "%)")
  )


p_top10 <- ggplot(
  top10_plot_data,
  aes(x = first_author_country, y = n, fill = n)
) +
  geom_col(
    width = 0.72,
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = label),
    hjust = -0.08,
    size = 3.4,
    color = col_text
  ) +
  coord_flip(clip = "off") +
  scale_fill_gradient(
    low = col_bar_light,
    high = col_bar_main
  ) +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    x = NULL,
    y = "Number of first-author publications",
    title = "A. Top 10 contributing countries"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 13, color = col_text),
    axis.title.x = element_text(face = "bold", size = 11, color = col_text),
    axis.text = element_text(size = 10, color = col_text),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "grey88", linewidth = 0.3),
    plot.margin = margin(8, 32, 8, 8)
  )


p_lorenz <- ggplot(
  lorenz_data_represented,
  aes(x = cumulative_countries, y = cumulative_publications)
) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.55,
    color = col_equality
  ) +
  geom_line(
    linewidth = 1.3,
    color = col_lorenz
  ) +
  annotate(
    "text",
    x = 0.30,
    y = 0.43,
    label = "Line of equality",
    size = 3.2,
    color = col_equality,
    angle = 42
  ) +
  annotate(
    "label",
    x = 0.68,
    y = 0.14,
    label = paste0("Gini = ", round(gini_represented_countries, 2)),
    size = 3.7,
    fontface = "bold",
    color = col_text,
    fill = "white",
    label.size = 0.25
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    labels = percent_format(accuracy = 1),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = percent_format(accuracy = 1),
    expand = c(0, 0)
  ) +
  labs(
    x = "Cumulative share of represented countries",
    y = "Cumulative share of publications",
    title = "B. Lorenz curve across 150 represented countries"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = col_text),
    axis.title = element_text(face = "bold", size = 11, color = col_text),
    axis.text = element_text(size = 10, color = col_text),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey88", linewidth = 0.3),
    plot.margin = margin(8, 8, 8, 8)
  )


fig1 <- p_top10 + p_lorenz +
  plot_layout(widths = c(1.08, 1))

fig1
