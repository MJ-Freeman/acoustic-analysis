

# Acoustic Monitoring on Railways

# Analysis Functions

# Purpose: reusable functions for analysis bird and bat acoustic monitoring
# data across UK, Spain and Portugal

# Functions tested seperately before being added to this script



#------------------------------------------------------------------------------
#1. Recording effort
#------------------------------------------------------------------------------

# looking at total recording instances and total hours of recordings


recording_effort <- function(data, 
                             datetime_col = "recording_datetime",
                             duration_col = "duration_s",
                             group_vars = c("Country", "device_id")) {
  required_columns <- c(
    "Country",
    "device_id",
    datetime_col,
    duration_col
  )
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  recordings <- data %>%
    dplyr::distinct(
      dplyr::across(
        dplyr::all_of(c(
          "Country",
          "device_id",
          datetime_col,
          duration_col))
        )
    )
  results <- recordings %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::summarise(
      Total_recordings = dplyr::n(),
      Total_hours = sum(.data[[duration_col]], na.rm = TRUE) / 3600,
      .groups = "drop"
    )
  return(results)
}



#------------------------------------------------------------------------------
#2. Species richness
#------------------------------------------------------------------------------

# looking at the number of unique species 


species_richness <- function(data,
                             species_col,
                             group_vars = "Country") {
  required_columns <- c(group_vars, species_col)
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  results <- data %>%
    dplyr::filter(!is.na(.data[[species_col]])) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::summarise(
      Species_richness = dplyr::n_distinct(.data[[species_col]]),
      .groups = "drop"
    )
  return(results)
}



#------------------------------------------------------------------------------
#3. Species distribution
#------------------------------------------------------------------------------

# looking at distribution of shared and unique species 
# across countries and devices


# create readable distribution labels

format_distribution_label <- function(present_groups, all_groups) {
  
  present_groups <- all_groups[all_groups %in% present_groups]
  
  if (length(present_groups) == length(all_groups)) {
    
    if (length(all_groups) == 3) {
      return("Shared by all three")
    } else if (length(all_groups) == 2) {
      return("Shared by both")
    } else {
      return("Shared by all groups")
    }
    
  } else if (length(present_groups) == 1) {
    
    return(paste(present_groups, "only"))
    
  } else {
    
    return(paste(
      paste(present_groups[-length(present_groups)], collapse = ", "),
      "and",
      present_groups[length(present_groups)],
      "only"
    ))
    
  }
}


# Detailed species distribution table

species_distribution <- function(data,
                                 species_col,
                                 group_col = "Country",
                                 common_name_col = NULL) {
  
  required_columns <- c(species_col, group_col, common_name_col)
  
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  all_groups <- unique(stats::na.omit(data[[group_col]]))
  
  species_data <- data %>%
    dplyr::filter(
      !is.na(.data[[species_col]]),
      !is.na(.data[[group_col]])
    ) %>%
    dplyr::mutate(
      Scientific_name = as.character(.data[[species_col]]),
      Group = as.character(.data[[group_col]])
    )
  
  if (is.null(common_name_col)) {
    
    species_data <- species_data %>%
      dplyr::mutate(Common_name = NA_character_)
    
  } else {
    
    species_data <- species_data %>%
      dplyr::mutate(
        Common_name = as.character(.data[[common_name_col]])
      )
    
  }
  
  results <- species_data %>%
    dplyr::distinct(Scientific_name, Common_name, Group) %>%
    dplyr::group_by(Scientific_name) %>%
    dplyr::summarise(
      Common_name = dplyr::first(
        stats::na.omit(Common_name),
        default = NA_character_
      ),
      Present_groups = list(unique(Group)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Distribution = vapply(
        Present_groups,
        format_distribution_label,
        character(1),
        all_groups = all_groups
      )
    ) %>%
    dplyr::select(
      Scientific_name,
      Common_name,
      Distribution
    ) %>%
    dplyr::arrange(Scientific_name)
  
  return(results)
}


# Summary of species overlap between groups

species_overlap_summary <- function(data,
                                    species_col,
                                    group_col = "Country",
                                    common_name_col = NULL) {
  
  distribution <- species_distribution(
    data,
    species_col = species_col,
    group_col = group_col,
    common_name_col = common_name_col
  )
  
  all_groups <- unique(stats::na.omit(data[[group_col]]))
  
  combinations <- unlist(
    lapply(
      rev(seq_along(all_groups)),
      function(n) {
        combn(all_groups, n, simplify = FALSE)
      }
    ),
    recursive = FALSE
  )
  
  possible_categories <- tibble::tibble(
    Distribution = vapply(
      combinations,
      format_distribution_label,
      character(1),
      all_groups = all_groups
    )
  )
  
  observed_categories <- distribution %>%
    dplyr::count(Distribution, name = "Number_of_species")
  
  results <- possible_categories %>%
    dplyr::left_join(
      observed_categories,
      by = "Distribution"
    ) %>%
    tidyr::replace_na(
      list(Number_of_species = 0L)
    )
  
  return(results)
}


#------------------------------------------------------------------------------
#4. Species dominance
#------------------------------------------------------------------------------

# looking at the most frequently detected species


species_dominance <- function(data,
                              species_col,
                              group_vars = "Country") {
  required_columns <- c(group_vars, species_col)
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  results <- data %>%
    dplyr::filter(!is.na(.data[[species_col]])) %>%
    dplyr::mutate(Species = .data[[species_col]]) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Species")))
    ) %>%
    dplyr::summarise(
      Detections = dplyr::n(),
      .groups = "drop"
    )
  results <- results %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::mutate(
      Total_detections = sum(Detections),
      Percentage = (Detections / Total_detections) *100,
      Rank = dplyr::min_rank(dplyr::desc(Detections))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(group_vars)),
      Rank
    )
  return(results)
}



#------------------------------------------------------------------------------
# Confidence of model ID
#------------------------------------------------------------------------------

# confidence summary - looking at numerical confidence scores

confidence_summary <- function(data,
                               score_col,
                               group_vars = "Country") {
  required_columns <- c(group_vars, score_col)
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  results <- data %>%
    dplyr::filter(!is.na(.data[[score_col]])) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::summarise(
      Number_of_scores = dplyr::n(),
      Mean_score = mean(.data[[score_col]]),
      Median_score = median(.data[[score_col]]),
      SD_score = sd(.data[[score_col]]),
      Minimum_score = min(.data[[score_col]]),
      Maximum_score = max(.data[[score_col]]),
      .groups = "drop"
    )
  return(results)
}



# confidence category - looking at "high", "low" 
# and "missing" categories where the models have been unable to identify 
# this category is unavailable in the Bat model output for Spain and Portugal

confidence_category <- function(data,
                                confidence_col, 
                                group_vars = "Country") {
  required_columns <- c(group_vars, confidence_col)
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  results <- data %>%
    dplyr::mutate(
      Confidence_category = dplyr::if_else(
        is.na(.data[[confidence_col]]),
        "Missing",
        as.character(.data[[confidence_col]])
      )
    ) %>%
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(c(group_vars, "Confidence_category"))
      )
    ) %>%
    dplyr::summarise(
      Detections = dplyr::n(),
      .groups = "drop"
    )
  results <- results %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::mutate(
      Total_detections = sum(Detections),
      Percentage = (Detections / Total_detections) * 100
    ) %>%
    dplyr::ungroup()
  return(results)
}



# dominant confidence - summarising confidence for most frequently detected sp.
# calculates: mean, median, sd, min and max scores 
# as well as % of detections above specified model confidence (0.5)

dominant_confidence <- function(data,
                                species_col,
                                score_col,
                                group_vars = "Country",
                                top_n = 3,
                                threshold = 0.5) {
  required_columns <- c(group_vars, species_col, score_col)
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  dominant_species <- species_dominance(
    data,
    species_col = species_col,
    group_vars = group_vars
  ) %>%
    dplyr::filter(Rank <= top_n) %>%
    dplyr::select(
      dplyr::all_of(group_vars),
      Species,
      Rank
    )
  
  results <- data %>%
    dplyr::filter(
      !is.na(.data[[species_col]]),
      !is.na(.data[[score_col]])
    ) %>%
    dplyr::mutate(
      Species = as.character(.data[[species_col]]),
      Confidence_value = as.numeric(.data[[score_col]])
    ) %>%
    dplyr::semi_join(
      dominant_species, 
      by = c(group_vars, "Species")
    ) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Species")))
    ) %>%
    dplyr::summarise(
      Total_detections = dplyr::n(),
      Mean_score = mean(Confidence_value),
      Median_score = median(Confidence_value),
      SD_score = sd(Confidence_value),
      Minimum_score = min(Confidence_value),
      Maximum_score = max(Confidence_value),
      Above_threshold = sum(Confidence_value >= threshold),
      Below_threshold = sum(Confidence_value < threshold),
      .groups = "drop")
  
  results <- results %>%
    dplyr::mutate(
      Above_percentage = (Above_threshold / Total_detections) * 100,
      Below_percentage = (Below_threshold / Total_detections) * 100
    ) %>%
    dplyr::left_join(
      dominant_species,
      by = c(group_vars, "Species")
    ) %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(group_vars)),
                   Rank
    )
  return(results)
}



#------------------------------------------------------------------------------
# Hourly activity
#------------------------------------------------------------------------------

# hourly activity - looking at activity patterns and peak detection times
# optional start_hour & end_hour for specific windows (useful for bats)

hourly_activity <- function(data,
                            datetime_col,
                            group_vars = "Country",
                            start_hour = NULL,
                            end_hour = NULL) {
  required_columns <- c(group_vars, datetime_col)
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  results <- data %>%
    dplyr::filter(!is.na(.data[[datetime_col]])) %>%
    dplyr::mutate(
      Hour = lubridate::hour(.data[[datetime_col]])
    )
  
  if(!is.null(start_hour) && !is.null(end_hour)) {
    if(start_hour <= end_hour) {
      results <- results %>%
        dplyr::filter(Hour >= start_hour, Hour <= end_hour)
    }else{
      results <- results %>%
        dplyr::filter(Hour >= start_hour | Hour <= end_hour)
    }
  }
  results <- results %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Hour")))
    ) %>%
    dplyr::summarise(
      Detections = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(group_vars)),
      Hour
    )
  return(results)
}



#dominant activity - hourly detection patterns of most frequently detected sp.
# optional start_hour & end_hour for specific windows (useful for bats)

dominant_activity <- function(data,
                              datetime_col,
                              species_col,
                              group_vars = "Country",
                              top_n = 3,
                              start_hour = NULL,
                              end_hour = NULL) {
  working_data <- data %>%
    dplyr::filter(
      !is.na(.data[[datetime_col]])
    ) %>%
    dplyr::mutate(
      Species = as.character(.data[[species_col]]),
      Hour = lubridate::hour(.data[[datetime_col]])
    )
  
  if (!is.null(start_hour) && !is.null(end_hour)) {
    if (start_hour <= end_hour) {
      working_data <- working_data %>%
        dplyr::filter(Hour >= start_hour, Hour <= end_hour)
    } else {
      working_data <- working_data %>%
        dplyr::filter(Hour >= start_hour | Hour <= end_hour)
    }
  }
  top_species <- species_dominance(
    working_data,
    species_col = species_col,
    group_vars = group_vars
  ) %>%
    dplyr::filter(Rank <= top_n) %>%
    dplyr::select(
      dplyr::all_of(group_vars),
      Species,
      Rank
    )
  
  overall_hours <- working_data %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Hour")))
    ) %>%
    dplyr::summarise(
      Overall_detections = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::mutate(
      Overall_percentage = Overall_detections /
        sum(Overall_detections) * 100
    ) %>%
    dplyr::ungroup()
  
  species_hours <- working_data %>%
    dplyr::filter(!is.na(Species)) %>%
    dplyr::semi_join(
      top_species,
      by = c(group_vars, "Species")
    ) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Species", "Hour")))
    ) %>%
    dplyr::summarise(
      Species_detections = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Species")))
    ) %>%
    dplyr::mutate(
      Species_percentage = Species_detections /
        sum(Species_detections) * 100
    ) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(
      top_species,
      by = c(group_vars, "Species")
    )
  
  hourly_comparison <- species_hours %>%
    dplyr::left_join(
      overall_hours,
      by = c(group_vars, "Hour")
    ) %>%
    dplyr::select(
      dplyr::all_of(group_vars),
      Species,
      Rank,
      Hour,
      Species_detections,
      Species_percentage,
      Overall_detections,
      Overall_percentage
    ) %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(group_vars)),
      Rank,
      Hour
    )
  
  overall_peaks <- overall_hours %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) %>%
    dplyr::summarise(
      Overall_peak_hour = Hour[which.max(Overall_detections)],
      Overall_peak_detections = max(Overall_detections),
      .groups = "drop"
    )
  
  peak_summary <- hourly_comparison %>%
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_vars, "Species", "Rank")))
    ) %>%
    dplyr::summarise(
      Species_peak_hour = Hour[which.max(Species_detections)],
      Species_peak_detections = max(Species_detections),
      Species_peak_percentage = max(Species_percentage),
      Overall_percentage_at_species_peak =
        Overall_percentage[which.max(Species_detections)],
      .groups = "drop"
    ) %>%
    dplyr::left_join(
      overall_peaks,
      by = group_vars
    ) %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(group_vars)),
      Rank
    )
  
  return(list(
    hourly = hourly_comparison,
    summary = peak_summary
  ))
}



























