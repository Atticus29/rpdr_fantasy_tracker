# RPDR Fantasy Tracker - Usage Instructions

## Overview

The **RPDR Fantasy Tracker** is an R-based scoring system for tracking predictions in a *RuPaul's Drag Race* fantasy league. Participants make predictions about which queens will win, place, and be eliminated each episode, and the system automatically calculates scores based on actual episode outcomes.

## Project Structure

```
rpdr_fantasy_tracker/
├── tracker.R                          # Main R script with scoring logic
├── [N]_s[season]_responses_*.csv      # CSV files containing predictions per episode
└── RPDR_S12_e3.csv                    # Example data for Season 12, Episode 3
```

## CSV File Format

Each CSV file contains prediction data with the following structure:

### Column Headers:
- **Email Address** - Participant's email
- **What is your name?** - Participant's display name
- **Who do you think will win?** - 1st place prediction
- **Who do you think will come in second?** - 2nd place prediction
- **Who do you think will come in third?** - 3rd place prediction
- ... (continues through 15th place for all contestants)
- **Who do you think will be the lovely fifteenth alternate?** - Final placement prediction

### Data Requirements:
- One row per participant
- Queen names must match exactly the actual episode results
- **Important**: No blank columns with just titles should exist anywhere in the data
- File naming convention: `[EpisodeNumber]_s[SeasonNumber]_responses_*.csv`

## How the Scoring Works

The main function `calculateNewScores()` awards points based on prediction accuracy:

### Points Awarded:
- **3 points** - Correctly predicting the eliminated queen (bottom 1)
- **2 points** - Correctly predicting the episode winner (top 1)
- **1 point** - Correctly predicting other queens in the bottom
- **1 point** - Correctly predicting other queens in the top

### Special Cases:

#### Tied Winners (`isThereATie = TRUE`)
When multiple queens tie for the win:
- Use `howManyPeopleTied` parameter to specify the number
- Each tied queen's predictor receives **2 points** (not averaged)

#### Double Save (`isThereADoubleSave = TRUE`)
When judges save both bottom queens (no elimination):
- Correctly predicting the eliminated position earns **1 point** (instead of 3)
- Each non-eliminated bottom queen correctly predicted earns **1 point**

## Using the Script

### Basic Workflow:

1. **Prepare CSV file** with predictions from all participants
2. **Load the CSV** into the script
3. **Define the actual results**:
   - `tops` - vector of queens in the top (starting with winner)
   - `bottoms` - vector of queens in the bottom (starting with eliminated)
4. **Call `calculateNewScores()`** with appropriate parameters
5. **Visualize results** with the barplot code

### Example Usage:

```R
# Load a CSV file
fileName = "2_s11_responses_soju_removed.csv"
data = read.csv(file = fileName, header = TRUE, sep = ",", stringsAsFactors = FALSE)

# Set up data
currentData = data
currentScores = c(rep(0, nrow(currentData)))

# Define actual episode results (from Watch Party)
tops = c("Yvie Oddly", "Scarlet Envy", "Plastique Tiara", "Shuga Cain")
bottoms = c("Kahanna Montrese", "Mercedes Iman Diamond")

# Calculate scores for the week
wk2Scores = calculateNewScores(
  currentData, 
  currentScores, 
  tops, 
  bottoms, 
  isThereATie = TRUE,          # There was a tied win this week
  howManyPeopleTied = 2,       # Two queens tied
  isThereADoubleSave = FALSE   # No double save
)

# Add score for late joiners (optional)
wk2Scores = c(wk2Scores, 1.583333)

# Visualize
barplot(wk2Scores, ylab = "Score", xaxt = "n", las = 2)
```

### Function Parameters:

```R
calculateNewScores(
  currentData,           # Data frame with predictions
  currentScores,         # Vector of current scores (usually all zeros for a week)
  tops,                  # Vector of top queens (winner first)
  bottoms,               # Vector of bottom queens (eliminated first)
  isThereATie = FALSE,          # Boolean: were there tied winners?
  howManyPeopleTied = 1,        # How many queens tied? (ignored if isThereATie=FALSE)
  isThereADoubleSave = FALSE    # Boolean: were both bottom queens saved?
)
```

## Tracking Multiple Weeks

The script shows how to accumulate scores across multiple episodes:

```R
# After calculating each week's scores (wk1Scores, wk2Scores, etc.)
scoreTable = rbind(wk1Scores, wk2Scores, wk3Scores, ...)
colnames(scoreTable) = currentData[, 2]  # Use participant names as columns

# Create stacked bar chart showing cumulative scores
barplot(
  scoreTable,
  ylab = "Score",
  xaxt = "n",
  las = 2,
  col = darkcols
)

# Add participant names on x-axis
text(cex = 1, x = x, y = -offset, currentData[, 2], xpd = TRUE, srt = 90)
```

## Input Formats & Considerations

### Queen Names:
- Must match exactly between predictions and actual results (case-sensitive)
- Use full names as they appear in official RuPaul's Drag Race records
- Special characters must be preserved (e.g., A'keria, Ra'jah, etc.)

### Participant Names:
- Can be any string (nicknames, pseudonyms, etc.)
- Extracted from column 2 of the CSV (`currentData[, 2]`)

### Vectors (tops & bottoms):
- Order matters! Provide in placement order
- `tops`: winner first, then high placers
- `bottoms`: eliminated queen first, then other bottom placements
- Must match queen names from CSV predictions exactly

### CSV Removal Workflow:
The filename pattern suggests eliminating contestants as they're eliminated:
- `1_s11_responses.csv` - Full roster
- `2_s11_responses_soju_removed.csv` - After Soju eliminated
- `3_s11_responses_sojuKahanna_removed.csv` - After Kahanna eliminated
- And so on...

This prevents eliminated queens from being predicted in future weeks.

## Dependencies

The script requires these R packages:
- `data.table` - Data manipulation
- `stringr` - String processing
- `RColorBrewer` - Color palettes for visualizations

Install with:
```R
install.packages(c("data.table", "stringr", "RColorBrewer"))
```

## Customization

### Directory Path:
Update `baseDir` variable to point to your data directory:
```R
baseDir = "/path/to/your/data/directory/"
```

### Color Schemes:
Modify the `brewer.pal()` color palette:
```R
darkcols <- brewer.pal(nrow(data), "Set2")  # Different palette
```

### Y-axis Limits:
Adjust barplot `ylim` as scores accumulate:
```R
ylim = c(0, 50)  # Scales chart for final weeks with higher scores
```

## Common Issues

### Scores Not Calculating:
- Verify queen names in CSV exactly match the `tops` and `bottoms` vectors
- Ensure CSV has no blank columns
- Check that CSV was loaded with correct path and encoding

### Visualization Issues:
- Adjust text rotation (`srt` parameter) for readability
- Modify y-axis offset in text positioning if labels overlap
- Increase figure size if names are cut off

### Wrong Point Values:
- Confirm `tops` vector starts with the actual winner
- Confirm `bottoms` vector starts with the actual eliminated queen
- Double-check `isThereATie` and `isThereADoubleSave` flags

## Output

### Scoring Output:
- Named vectors with scores for each participant
- One score per participant per episode

### Visualization:
- Stacked bar charts showing cumulative scores across weeks
- Participant names labeled on x-axis
- Color-coded bars for visual distinction

## Notes

- Participants who join late can be assigned an averaged score from their weeks of participation
- The system is designed for single-season tracking but can be adapted for multi-season
- Comments in the original script indicate some TODOs (e.g., improved sum aggregation for final totals)
