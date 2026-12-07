

# Acoustic Monitoring on Railways

# Analysis Summaries

# Purpose: summaries for analysis of bird and bat acoustic monitoring
# data across UK, Spain and Portugal



# Filtered country data

# -------------------------
# UK
# -------------------------

uk_bird <- bird_data %>%
  dplyr::filter(Country == "UK")


uk_bat <- bat_data %>%
  dplyr::filter(Country == "UK")


# -------------------------
# Spain
# -------------------------

es_bird <- bird_data %>%
  dplyr::filter(Country == "Spain")


es_bat <- bat_data %>%
  dplyr::filter(Country == "Spain")


# -------------------------
# Portugal
# -------------------------

pt_bird <- bird_data %>%
  dplyr::filter(Country == "Portugal")


pt_bat <- bat_data %>%
  dplyr::filter(Country == "Portugal")






# -------------------------
# 1. Species richness
# -------------------------

# Country data

bird_richness <- species_richness(
  bird_data,
  species_col = "scientific_name",
  group_vars = "Country"
)

bat_richness <- species_richness(
  bat_data,
  species_col = "species_standardised",
  group_vars = "Country"
)

# UK data

uk_bird_richness <- species_richness(
  uk_bird,
  species_col = "scientific_name",
  group_vars = "Location"
)

uk_bat_richness <- species_richness(
  uk_bat,
  species_col = "species_standardised",
  group_vars = "Location"
)

# Spain data

es_bird_richness <- species_richness(
  es_bird,
  species_col = "scientific_name",
  group_vars = "Location"
)

es_bat_richness <- species_richness(
  es_bat,
  species_col = "species_standardised",
  group_vars = "Location"
)

# -------------------------
# 2. Recording effort
# -------------------------

# Country data

bird_effort <- recording_effort(
  bird_data,
  datetime_col = "recording_datetime",
  group_vars = "Country"
)

bird_effort_table <- bird_effort %>%
  dplyr::left_join(
    bird_richness, by = "Country") %>%
  dplyr::bind_rows(
    bird_effort %>% 
      dplyr::summarise(
        Country = "Total", 
        Total_recordings = sum(
        Total_recordings, na.rm = TRUE),
        Total_hours = sum(
        Total_hours, na.rm = TRUE)) %>%
      dplyr::mutate(
        Species_richness = dplyr::n_distinct(
          bird_data$scientific_name, na.rm = TRUE
        )
      )
)

bat_effort <- recording_effort(
  bat_data,
  datetime_col = "event_datetime",
  group_vars = "Country"
)

bat_effort_table <- bat_effort %>%
  dplyr::left_join(
    bat_richness, by = "Country") %>%
  dplyr::bind_rows(
    bat_effort %>% 
      dplyr::summarise(
        Country = "Total", 
        Total_recordings = sum(
          Total_recordings, na.rm = TRUE),
        Total_hours = sum(
          Total_hours, na.rm = TRUE)) %>%
      dplyr::mutate(
        Species_richness = dplyr::n_distinct(
          bat_data$species_standardised, na.rm = TRUE
        )
      )
  )

# UK data

uk_bird_effort <- recording_effort(
  uk_bird,
  datetime_col = "recording_datetime",
  group_vars = "Location"
)

uk_bat_effort <- recording_effort(
  uk_bat,
  datetime_col = "event_datetime",
  group_vars = "Location"
)

# Spain data

es_bird_effort <- recording_effort(
  es_bird,
  datetime_col = "recording_datetime",
  group_vars = "Location"
)

es_bat_effort <- recording_effort(
  es_bat,
  datetime_col = "event_datetime",
  group_vars = "Location"
)

# -------------------------
# 3. Species distribution
# -------------------------

# Country data

bird_overlap <- species_distribution(
  bird_data,
  species_col = "scientific_name",
  group_col = "Country",
  common_name = "common_name"
)

bird_overlap_summary <- species_overlap_summary(
  bird_data,
  species_col = "scientific_name",
  group_col = "Country",
  common_name_col = "common_name"
)


bat_overlap <- species_distribution(
  bat_data,
  species_col = "species_standardised",
  group_col = "Country"
)

bat_overlap_summary <- species_overlap_summary(
  bat_data,
  species_col = "species_standardised",
  group_col = "Country"
)

# UK data

uk_bird_overlap <- species_distribution(
  uk_bird,
  species_col = "scientific_name",
  group_col = "Location",
  common_name = "common_name"
)

uk_bird_overlap_summary <- species_overlap_summary(
  uk_bird,
  species_col = "scientific_name",
  group_col = "Location",
  common_name_col = "common_name"
)


uk_bat_overlap <- species_distribution(
  uk_bat,
  species_col = "species_standardised",
  group_col = "Location"
)

uk_bat_overlap_summary <- species_overlap_summary(
  uk_bat,
  species_col = "species_standardised",
  group_col = "Location"
)

# Spain data

es_bird_overlap <- species_distribution(
  es_bird,
  species_col = "scientific_name",
  group_col = "Location",
  common_name = "common_name"
)

es_bird_overlap_summary <- species_overlap_summary(
  es_bird,
  species_col = "scientific_name",
  group_col = "Location",
  common_name_col = "common_name"
)


es_bat_overlap <- species_distribution(
  es_bat,
  species_col = "species_standardised",
  group_col = "Location"
)

es_bat_overlap_summary <- species_overlap_summary(
  es_bat,
  species_col = "species_standardised",
  group_col = "Location"
)

# -------------------------
# 4. Species dominance
# -------------------------

# Country data

bird_dominance <- species_dominance(
  bird_data,
  species_col = "scientific_name",
  group_vars = "Country"
)

bat_dominance <- species_dominance(
  bat_data,
  species_col = "species_standardised",
  group_vars = "Country"
)

# UK data

uk_bird_dominance <- species_dominance(
  uk_bird,
  species_col = "scientific_name",
  group_vars = "Location"
)

uk_bat_dominance <- species_dominance(
  uk_bat,
  species_col = "species_standardised",
  group_vars = "Location"
)

# Spain data

es_bird_dominance <- species_dominance(
  es_bird,
  species_col = "scientific_name",
  group_vars = "Location"
)

es_bat_dominance <- species_dominance(
  es_bat,
  species_col = "species_standardised",
  group_vars = "Location"
)


# -------------------------
# 5. Confidence summaries
# -------------------------

# Country data

bird_confidence <- confidence_summary(
  bird_data,
  score_col = "confidence",
  group_vars = "Country"
)

bat_confidence_UK <- confidence_summary(
  bat_data %>% dplyr::filter(Country == "UK"),
  score_col = "species_prob",
  group_vars = "Country"
)

bat_confidence_ES_PT <- confidence_summary(
  bat_data %>% dplyr::filter(Country %in% c("Spain", "Portugal")),
  score_col = "prob_mean",
  group_vars = "Country"
)

# -------------------------
# 6. Confidence of dominant species
# -------------------------

# Country data

bird_dominant_confidence <- dominant_confidence(
  bird_data,
  species_col = "scientific_name",
  score_col = "confidence",
  group_vars = "Country",
  top_n = 3,
  threshold = 0.5
)

bat_dominant_confidence_UK <- dominant_confidence(
  bat_data %>% dplyr::filter(Country == "UK"),
  species_col = "species_standardised",
  score_col = "species_prob",
  group_vars = "Country",
  top_n = 3
)

bat_dominant_confidence_ES_PT <- dominant_confidence(
  bat_data %>% dplyr::filter(Country %in% c("Spain", "Portugal")),
  species_col = "species_standardised",
  score_col = "prob_mean",
  group_vars = "Country",
  top_n = 3
)

# UK data

uk_bird_dominant_confidence <- dominant_confidence(
  uk_bird,
  species_col = "scientific_name",
  score_col = "confidence",
  group_vars = "Location",
  top_n = 3,
  threshold = 0.5
)

uk_bat_dominant_confidence <- dominant_confidence(
  uk_bat,
  species_col = "species_standardised",
  score_col = "species_prob",
  group_vars = "Location",
  top_n = 3,
  threshold = 0.5
)

# -------------------------
# 7. Hourly activity
# -------------------------

# Country data

bird_activity <- hourly_activity(
  bird_data,
  datetime_col = "recording_datetime",
  group_vars = "Country"
)

bat_activity <- hourly_activity(
  bat_data,
  datetime_col = "event_datetime",
  group_vars = "Country",
  start_hour = 20,
  end_hour = 7
)

bird_dominant_activity <- dominant_activity(
  bird_data,
  datetime_col = "recording_datetime",
  species_col = "scientific_name",
  group_vars = "Country",
  top_n = 3
)

bat_dominant_activity <- dominant_activity(
  bat_data,
  datetime_col = "event_datetime",
  species_col = "species_standardised",
  group_vars = "Country",
  top_n = 3,
  start_hour = 20,
  end_hour = 7
)


# UK data

uk_bird_activity <- hourly_activity(
  uk_bird,
  datetime_col = "recording_datetime",
  group_vars = "Location"
)

uk_bat_activity <- hourly_activity(
  uk_bat,
  datetime_col = "event_datetime",
  group_vars = "Location",
  start_hour = 20,
  end_hour = 7
)

uk_bird_dominant_activity <- dominant_activity(
  uk_bird,
  datetime_col = "recording_datetime",
  species_col = "scientific_name",
  group_vars = "Location",
  top_n = 3
)

uk_bat_dominant_activity <- dominant_activity(
  uk_bat,
  datetime_col = "event_datetime",
  species_col = "species_standardised",
  group_vars = "Location",
  top_n = 3,
  start_hour = 20,
  end_hour = 7
)
