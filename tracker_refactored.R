# RPDR Fantasy Tracker - Refactored Version
# Improved for robustness, maintainability, and flexibility

# ============================================================================
# 1. CONFIGURATION & CONSTANTS
# ============================================================================

# Scoring configuration - easy to adjust
SCORING_CONFIG <- list(
  loser_eliminated = 3,       # Points for correctly predicting eliminated queen
  loser_non_double_save = 3,  # Points for predicting queen in bottom (normal)
  loser_double_save = 1,      # Points for predicting queen in bottom (double save)
  winner = 2,                 # Points for correctly predicting winner
  bottom_placement = 1,       # Points for other queens in bottom
  top_placement = 1           # Points for other queens in top
)

# Directory and file settings
BASE_DIR <- "/Users/markfisher/Sites/rpdr_fantasy_tracker/"
SEASON <- 11

# Color scheme
COLOR_PALETTE <- "Paired"

# Plot settings
PLOT_SETTINGS <- list(
  font_size = 1,
  text_rotation = 90,
  margin_adjustment_per_week = 0.5,  # Increases y-margin for each week
  base_y_margin = 0.8
)

# ============================================================================
# 2. HELPER FUNCTIONS
# ============================================================================

#' Extract column by name from data frame
#' 
#' Provides a safe way to access columns using names instead of indices,
#' making the code robust to column reordering
#'
#' @param data Data frame to extract from
#' @param col_name Column name to extract
#' @return Vector of column values, or NA with warning if not found
#'
getColumnByName <- function(data, col_name) {
  if (!col_name %in% colnames(data)) {
    warning(paste("Column not found:", col_name))
    return(NA)
  }
  return(data[[col_name]])
}

#' Get indices of predictions (all columns except participant name)
#'
#' Dynamically identifies which columns contain predictions by excluding
#' the participant name column
#'
#' @param data Data frame with predictions
#' @return Vector of column indices for predictions
#'
getPredictionColumns <- function(data) {
  # First column is participant name, rest are predictions
  seq(2, ncol(data))
}

#' Validate CSV file structure and data
#'
#' Checks that the CSV has expected columns and that queen names are present
#'
#' @param data Data frame to validate
#' @param expected_queens Vector of queen names to check for
#' @return List with $valid (logical) and $errors (character vector)
#'
validateWeekData <- function(data, expected_queens = NULL) {
  errors <- c()
  
  # Check participant name column exists
  if (!"What is your name?" %in% colnames(data)) {
    errors <- c(errors, "Missing 'What is your name?' column")
  }
  
  # Check for prediction columns
  if (ncol(data) < 2) {
    errors <- c(errors, "Data must have at least participant name and one prediction")
  }
  
  # Check for empty rows
  if (any(rowSums(is.na(data)) == ncol(data))) {
    errors <- c(errors, "Found completely empty rows")
  }
  
  # Validate queen names if provided
  if (!is.null(expected_queens)) {
    for (queen in expected_queens) {
      found <- any(unlist(data) == queen, na.rm = TRUE)
      if (!found) {
        errors <- c(errors, paste("Queen not found in predictions:", queen))
      }
    }
  }
  
  list(
    valid = length(errors) == 0,
    errors = errors
  )
}

#' Trim whitespace from string vectors
#'
#' Removes leading/trailing spaces that can cause matching failures
#'
#' @param x Character vector
#' @return Trimmed character vector
#'
trimWhitespace <- function(x) {
  if (is.character(x)) {
    return(trimws(x))
  }
  return(x)
}

#' Clean and normalize queen names for comparison
#'
#' Removes extra whitespace and normalizes case for matching
#'
#' @param names Character vector of names
#' @return Normalized names
#'
normalizeNames <- function(names) {
  trimws(tolower(names))
}

#' Calculate scores for a single week
#'
#' Core scoring function - moved to separate function for reusability
#' and clarity. Handles special cases (ties, double saves) cleanly.
#'
#' @param currentData Data frame with predictions
#' @param currentScores Vector of current scores (usually zeros for new week)
#' @param tops Vector of queens in top (winner first)
#' @param bottoms Vector of queens in bottom (eliminated first)
#' @param isThereATie Logical - were there tied winners?
#' @param howManyPeopleTied Integer - number of tied winners
#' @param isThereADoubleSave Logical - were both bottom queens saved?
#' @param scoring Configuration list with point values
#' @return Updated scores vector
#'
calculateNewScores <- function(
  currentData, 
  currentScores, 
  tops, 
  bottoms, 
  isThereATie = FALSE, 
  howManyPeopleTied = 1, 
  isThereADoubleSave = FALSE,
  scoring = SCORING_CONFIG
) {
  
  # Normalize all names for consistent matching
  tops <- normalizeNames(tops)
  bottoms <- normalizeNames(bottoms)
  dataNames <- apply(currentData[, getPredictionColumns(currentData), drop = FALSE], 
                     c(1, 2), 
                     normalizeNames)
  
  # Award points for bottom/loser prediction
  if (isThereADoubleSave == TRUE) {
    # Double save: only 1 point for bottom prediction
    predictedLosers <- normalizeNames(currentData[, ncol(currentData)])
    currentScores[which(predictedLosers == bottoms[1])] <- 
      currentScores[which(predictedLosers == bottoms[1])] + scoring$loser_double_save
  } else {
    # Normal case: 3 points for correctly predicting eliminated queen
    predictedLosers <- normalizeNames(currentData[, ncol(currentData)])
    currentScores[which(predictedLosers == bottoms[1])] <- 
      currentScores[which(predictedLosers == bottoms[1])] + scoring$loser_eliminated
  }
  
  # Award points for winner prediction
  predictedEpisodeWinners <- normalizeNames(currentData[, 2])
  
  if (isThereATie == TRUE) {
    # Tied winners: award points to anyone who predicted any tied winner
    tracker <- rep(0, nrow(currentData))
    for (i in 1:howManyPeopleTied) {
      for (j in 2:(2 + howManyPeopleTied - 1)) {
        matches <- which(tops[i] == dataNames[, j - 1])  # Adjust for matrix indexing
        tracker[matches] <- tracker[matches] + 1
      }
    }
    currentScores[which(tracker >= 1)] <- 
      currentScores[which(tracker >= 1)] + scoring$winner
  } else {
    # Single winner: award to those who predicted that specific queen
    currentScores[which(predictedEpisodeWinners == tops[1])] <- 
      currentScores[which(predictedEpisodeWinners == tops[1])] + scoring$winner
  }
  
  # Award points for other bottom placements
  if (isThereADoubleSave == TRUE) {
    # Double save: award points for other non-eliminated bottom queens
    currentScores[which(predictedLosers %in% bottoms[1:(length(bottoms)-1)])] <- 
      currentScores[which(predictedLosers %in% bottoms[1:(length(bottoms)-1)])] + 
      scoring$bottom_placement
    
    for (i in 2:(length(bottoms) - 1)) {
      bottomCandidate <- normalizeNames(currentData[, ncol(currentData) - (i - 1)])
      currentScores[which(bottomCandidate %in% bottoms[1:(length(bottoms)-1)])] <- 
        currentScores[which(bottomCandidate %in% bottoms[1:(length(bottoms)-1)])] + 
        scoring$bottom_placement
    }
  } else {
    # Normal case: award for queens in bottom 2 or more
    currentScores[which(predictedLosers %in% bottoms[2:length(bottoms)])] <- 
      currentScores[which(predictedLosers %in% bottoms[2:length(bottoms)])] + 
      scoring$bottom_placement
    
    for (i in 2:length(bottoms)) {
      bottomCandidate <- normalizeNames(currentData[, ncol(currentData) - (i - 1)])
      currentScores[which(bottomCandidate %in% bottoms)] <- 
        currentScores[which(bottomCandidate %in% bottoms)] + 
        scoring$bottom_placement
    }
  }
  
  # Award points for other top placements
  currentScores[which(predictedEpisodeWinners %in% tops[2:length(tops)])] <- 
    currentScores[which(predictedEpisodeWinners %in% tops[2:length(tops)])] + 
    scoring$top_placement
  
  for (i in 2:length(tops)) {
    topCandidate <- normalizeNames(currentData[, 1 + i])
    currentScores[which(topCandidate %in% tops)] <- 
      currentScores[which(topCandidate %in% tops)] + 
      scoring$top_placement
  }
  
  return(currentScores)
}

#' Process a single week of predictions
#'
#' Reads a CSV file, validates it, and calculates scores
#'
#' @param week_number Integer week number
#' @param filename Character filename to read
#' @param tops Vector of top queens for this week
#' @param bottoms Vector of bottom queens for this week
#' @param special_case List with tie/double_save parameters, or NULL
#' @return List with $data, $scores, $valid, $errors
#'
processWeek <- function(
  week_number, 
  filename, 
  tops, 
  bottoms, 
  special_case = NULL
) {
  
  filepath <- file.path(BASE_DIR, filename)
  
  # Try to read the file
  if (!file.exists(filepath)) {
    return(list(
      valid = FALSE,
      errors = paste("File not found:", filepath),
      data = NULL,
      scores = NULL
    ))
  }
  
  tryCatch({
    data <- read.csv(
      file = filepath, 
      header = TRUE, 
      sep = ",", 
      stringsAsFactors = FALSE
    )
    
    # Validate structure
    validation <- validateWeekData(data, c(tops, bottoms))
    
    if (!validation$valid) {
      return(list(
        valid = FALSE,
        errors = validation$errors,
        data = NULL,
        scores = NULL,
        week = week_number
      ))
    }
    
    # Rename first column for consistency
    colnames(data)[1] <- "What is your name?"
    
    # Initialize scores
    scores <- rep(0, nrow(data))
    
    # Calculate scores with special case handling
    if (!is.null(special_case)) {
      scores <- calculateNewScores(
        data, 
        scores, 
        tops, 
        bottoms,
        isThereATie = special_case$tie %||% FALSE,
        howManyPeopleTied = special_case$howManyPeopleTied %||% 1,
        isThereADoubleSave = special_case$double_save %||% FALSE
      )
    } else {
      scores <- calculateNewScores(data, scores, tops, bottoms)
    }
    
    return(list(
      valid = TRUE,
      errors = c(),
      data = data,
      scores = scores,
      week = week_number
    ))
    
  }, error = function(e) {
    list(
      valid = FALSE,
      errors = paste("Error processing file:", e$message),
      data = NULL,
      scores = NULL,
      week = week_number
    )
  })
}

#' Plot cumulative scores across weeks
#'
#' Creates a stacked bar chart showing scores by participant over time
#'
#' @param score_matrix Matrix of scores (weeks × participants)
#' @param participant_names Character vector of participant names
#' @param title Character title for plot
#' @return Invisibly returns the plot coordinates from barplot()
#'
plotCumulativeScores <- function(score_matrix, participant_names, title = NULL) {
  
  num_weeks <- nrow(score_matrix)
  num_participants <- ncol(score_matrix)
  
  # Generate colors
  if (requireNamespace("RColorBrewer", quietly = TRUE)) {
    color_palette_size <- max(num_weeks * 2, 3)
    if (color_palette_size > 11) {
      colorRampFunction <- colorRampPalette(
        RColorBrewer::brewer.pal(11, COLOR_PALETTE)
      )
      colors <- colorRampFunction(color_palette_size)
    } else {
      colors <- RColorBrewer::brewer.pal(color_palette_size, COLOR_PALETTE)
    }
  } else {
    # Fallback if RColorBrewer not available
    colors <- rainbow(num_weeks)
  }
  
  # Calculate y-axis limit dynamically
  max_score <- max(score_matrix, na.rm = TRUE)
  y_limit <- max_score * 1.3  # 30% padding
  
  # Create plot
  x_coords <- barplot(
    score_matrix,
    ylab = "Cumulative Score",
    xaxt = "n",
    las = 2,
    col = colors,
    ylim = c(0, y_limit),
    main = title
  )
  
  # Calculate dynamic y-offset for labels
  y_offset <- PLOT_SETTINGS$base_y_margin + 
    (num_weeks * PLOT_SETTINGS$margin_adjustment_per_week)
  
  # Add participant name labels on x-axis
  text(
    cex = PLOT_SETTINGS$font_size,
    x = x_coords,
    y = -y_offset,
    participant_names,
    xpd = TRUE,
    srt = PLOT_SETTINGS$text_rotation
  )
  
  invisible(x_coords)
}

#' Generate a report of scores across all weeks
#'
#' Creates a formatted report with final rankings
#'
#' @param score_matrix Matrix of scores (weeks × participants)
#' @param participant_names Character vector of participant names
#' @return Data frame with rankings and statistics
#'
generateScoreReport <- function(score_matrix, participant_names) {
  
  final_scores <- colSums(score_matrix, na.rm = TRUE)
  
  report <- data.frame(
    Rank = rank(-final_scores, ties.method = "min"),
    Name = participant_names,
    FinalScore = final_scores,
    WeeksPlayed = colSums(!is.na(score_matrix)),
    AverageScore = final_scores / colSums(!is.na(score_matrix)),
    stringsAsFactors = FALSE
  )
  
  # Sort by rank
  report <- report[order(report$Rank), ]
  rownames(report) <- NULL
  
  return(report)
}

#' Null coalescing operator - replaces NULL with default value
#' 
#' @param x Value to test
#' @param y Default value if x is NULL
#' @return x if not NULL, otherwise y
#'
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# ============================================================================
# 3. MAIN EXECUTION
# ============================================================================

# Define all weeks in a data structure - much easier to modify!
WEEKS_DATA <- list(
  list(
    week = 1,
    file = "1_s11_responses.csv",
    tops = c("Brooke Lynn Hytes", "A'keria Chanel Davenport", 
             "Plastique Tiara", "Vanessa Vanjie Mateo"),
    bottoms = c("Soju", "Kahanna Montrese"),
    special_case = NULL
  ),
  list(
    week = 2,
    file = "2_s11_responses_soju_removed.csv",
    tops = c("Yvie Oddly", "Scarlet Envy", "Plastique Tiara", "Shuga Cain"),
    bottoms = c("Kahanna Montrese", "Mercedes Iman Diamond"),
    special_case = list(tie = TRUE, howManyPeopleTied = 2)
  ),
  list(
    week = 3,
    file = "3_s11_responses_sojuKahanna_removed.csv",
    tops = c("Nina West", "Vanessa Vanjie Mateo", "Ariel Versace"),
    bottoms = c("Honey Davenport", "Shuga Cain", "A'keria Chanel Davenport", 
                "Scarlet Envy", "Ra'jah O'Hara", "Plastique Tiara"),
    special_case = NULL
  ),
  list(
    week = 4,
    file = "4_s11_responses_sojuKahannaHoney_removed.csv",
    tops = c("Silky Nutmeg Ganache", "Brooke Lynn Hytes", "Yvie Oddly"),
    bottoms = c("Mercedes Iman Diamond", "Ra'jah O'Hara", "Vanessa Vanjie Mateo"),
    special_case = NULL
  ),
  list(
    week = 5,
    file = "5_s11_responses_sojuKahannaHoneyMercedes_removed.csv",
    tops = c("A'keria Chanel Davenport", "Brooke Lynn Hytes", "Yvie Oddly", 
             "Silky Nutmeg Ganache", "Shuga Cain"),
    bottoms = c("Scarlet Envy", "Ra'jah O'Hara", "Nina West"),
    special_case = NULL
  ),
  list(
    week = 6,
    file = "6_s11_responses_sojuKahannaHoneyMercedesAriel_removed.csv",
    tops = c("Brooke Lynn Hytes", "Plastique Tiara", "Yvie Oddly"),
    bottoms = c("Ariel Versace", "Shuga Cain", "Silky Nutmeg Ganache"),
    special_case = NULL
  ),
  list(
    week = 7,
    file = "7_s11_responses_sojuKahannaHoneyMercedesArielScarlet_removed.csv",
    tops = c("Plastique Tiara", "Brooke Lynn Hytes", "Yvie Oddly"),
    bottoms = c("Ra'jah O'Hara", "A'keria Chanel Davenport", "Nina West"),
    special_case = NULL
  ),
  list(
    week = 8,
    file = "8_s11_responses_sojuKahannaHoneyMercedesArielScarletRajah_removed.csv",
    tops = c("Silky Nutmeg Ganache", "Shuga Cain", "Nina West"),
    bottoms = c("Brooke Lynn Hytes", "Yvie Oddly", "Vanessa Vanjie Mateo"),
    special_case = list(double_save = TRUE)
  ),
  list(
    week = 9,
    file = "9_s11_responses_sojuKahannaHoneyMercedesArielScarletRajah_removed.csv",
    tops = c("A'keria Chanel Davenport", "Brooke Lynn Hytes", "Silky Nutmeg Ganache"),
    bottoms = c("Plastique Tiara", "Vanessa Vanjie Mateo", "Shuga Cain"),
    special_case = NULL
  ),
  list(
    week = 10,
    file = "10_s11_responses_sojuKahannaHoneyMercedesArielScarletRajahPlastique_removed.csv",
    tops = c("Nina West", "Brooke Lynn Hytes"),
    bottoms = c("Shuga Cain", "Vanessa Vanjie Mateo"),
    special_case = NULL
  ),
  list(
    week = 11,
    file = "11_s11_responses_sojuKahannaHoneyMercedesArielScarletRajahPlastiqueShugah_removed copy.csv",
    tops = c("Brooke Lynn Hytes", "Vanessa Vanjie Mateo", "A'keria Chanel Davenport"),
    bottoms = c("Nina West", "Silky Nutmeg Ganache", "Yvie Oddly"),
    special_case = NULL
  ),
  list(
    week = 12,
    file = "12_s11_responses_sojuKahannaHoneyMercedesArielScarletRajahPlastiqueShugahNina_removed.csv",
    tops = c("Yvie Oddly", "A'keria Chanel Davenport", "Silky Nutmeg Ganache"),
    bottoms = c("Vanessa Vanjie Mateo", "Brooke Lynn Hytes"),
    special_case = NULL
  ),
  list(
    week = 13,
    file = "13_s11_responses_sojuKahannaHoneyMercedesArielScarletRajahPlastiqueShugahNinaVanjie_removed.csv",
    tops = c("Yvie Oddly"),
    bottoms = c("Brooke Lynn Hytes", "A'keria Chanel Davenport", "Silky Nutmeg Ganache"),
    special_case = NULL
  )
)

# Process all weeks
week_results <- list()
all_scores <- list()

cat("Processing weeks...\n")

for (week_info in WEEKS_DATA) {
  cat(sprintf("  Week %d: %s... ", week_info$week, week_info$file))
  
  result <- processWeek(
    week_number = week_info$week,
    filename = week_info$file,
    tops = week_info$tops,
    bottoms = week_info$bottoms,
    special_case = week_info$special_case
  )
  
  if (result$valid) {
    cat("✓\n")
    week_results[[week_info$week]] <- result
    all_scores[[week_info$week]] <- result$scores
  } else {
    cat("✗\n")
    cat(sprintf("    Errors: %s\n", paste(result$errors, collapse="; ")))
  }
}

# Check if we have any valid results
if (length(week_results) == 0) {
  stop("No weeks processed successfully!")
}

# Get participant names from first valid week
participant_names <- week_results[[1]]$data[[1]]

# Create score matrix: weeks × participants
score_matrix <- do.call(rbind, all_scores)
colnames(score_matrix) <- participant_names

cat("\n")
cat("=" %p% 70, "\n")
cat("FINAL RESULTS\n")
cat("=" %p% 70, "\n")
cat("\n")

# Generate and display report
report <- generateScoreReport(score_matrix, participant_names)
print(report)

cat("\n")
cat("Generating cumulative scores plot...\n")

# Create visualization
dev.new()  # Open new plot window
plotCumulativeScores(
  score_matrix, 
  participant_names,
  title = paste("RPDR Season", SEASON, "Fantasy League - Cumulative Scores")
)

cat("✓ Plot complete!\n")

# Optional: Save results to CSV
results_file <- file.path(BASE_DIR, paste0("final_scores_s", SEASON, ".csv"))
write.csv(report, file = results_file, row.names = FALSE)
cat(sprintf("✓ Results saved to: %s\n", results_file))
