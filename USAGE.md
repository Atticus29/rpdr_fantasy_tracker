# RPDR Fantasy Tracker - Usage Instructions

## Overview

The **RPDR Fantasy Tracker** is an R-based scoring system for tracking predictions in a *RuPaul's Drag Race* fantasy league. Participants make predictions about which queens will win, place, and be eliminated each episode, and the system automatically calculates scores based on actual episode outcomes.

**🎉 Version 2.0 Available**: A refactored, more robust version is now available as [tracker_refactored.R](tracker_refactored.R). See [Version Comparison](#version-comparison) below for details.

## Project Structure

```
rpdr_fantasy_tracker/
├── tracker.R                          # Original script (working, may be hard to maintain)
├── tracker_refactored.R               # NEW: Refactored version (recommended for Season 12+)
├── [N]_s[season]_responses_*.csv      # CSV files containing predictions per episode
└── RPDR_S12_e3.csv                    # Example data for Season 12, Episode 3
```

## CSV File Format

Each CSV file contains prediction data with the following structure:

### Column Headers (Email Address column now removed):
- **What is your name?** - Participant's display name (first column)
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
- **Email addresses have been removed** from all CSV files for privacy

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

### Which Version to Use?

**Choose `tracker_refactored.R` if you:**
- ✅ Are tracking Season 12 or later
- ✅ Want better error messages and validation
- ✅ Plan to extend functionality
- ✅ Want automatic calculations and configurations
- ✅ Prefer data-driven approach to code duplication

**Use `tracker.R` (original) if you:**
- ✅ Are only analyzing Season 11 data
- ✅ Prefer minimal changes
- ✅ Are comfortable with current approach

---

## 🆕 Using the Refactored Version (tracker_refactored.R)

The refactored version uses a data-driven approach that's much easier to maintain and extend. Here's how to use it:

### Quick Start: 3 Steps

#### 1. Configure Your Scoring (Optional)
At the top of the script, adjust scoring rules if needed:

```R
SCORING_CONFIG <- list(
  loser_eliminated = 3,       # Points for predicting eliminated queen
  loser_non_double_save = 3,  # Points for other bottom placements
  loser_double_save = 1,      # Points when both queens are saved
  winner = 2,                 # Points for predicting winner
  bottom_placement = 1,       # Points for other bottom queens
  top_placement = 1           # Points for other top queens
)
```

#### 2. Add Your Weeks
Modify the `WEEKS_DATA` list with your episode results:

```R
WEEKS_DATA <- list(
  list(
    week = 1,
    file = "1_s12_responses.csv",
    tops = c("Winner Name", "Runner-up1", "Runner-up2"),
    bottoms = c("Eliminated Name", "Bottom2"),
    special_case = NULL
  ),
  list(
    week = 2,
    file = "2_s12_responses_removed.csv",
    tops = c("Winner Name", ...),
    bottoms = c("Eliminated Name", ...),
    special_case = list(tie = TRUE, howManyPeopleTied = 2)
  ),
  # ... add more weeks ...
)
```

#### 3. Run the Script
```R
source("tracker_refactored.R")
# Script will:
# - Validate all data
# - Calculate scores
# - Display results
# - Generate cumulative plot
# - Save final_scores_sXX.csv
```

### Adding Weeks (Simple!)

To add a new week, just add this to `WEEKS_DATA`:

```R
list(
  week = N,
  file = "N_s12_responses_*.csv",
  tops = c("Winner", "Runner-up1", ...),
  bottoms = c("Eliminated", "Bottom2", ...),
  special_case = NULL  # or list(tie=TRUE, howManyPeopleTied=2)
)
```

That's it! No need to copy-paste 35 lines like the original version.

### Special Cases

#### Tied Winners:
```R
special_case = list(tie = TRUE, howManyPeopleTied = 2)
```

#### Double Save (Both queens saved):
```R
special_case = list(double_save = TRUE)
```

#### Normal Week:
```R
special_case = NULL
```

### Output

The refactored script automatically:
- ✅ Validates CSV structure
- ✅ Checks queen name matches
- ✅ Reports errors clearly
- ✅ Saves results to CSV file
- ✅ Generates cumulative scores plot
- ✅ Displays formatted ranking table

### Error Messages

If something goes wrong, you'll get clear error messages:

```
Week 7: 7_s12_responses_removed.csv... ✗
  Errors: Queen not found in predictions: "Honey Davenport"
```

---

## 🔄 Using the Original Version (tracker.R)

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

### tracker_refactored.R:
- `RColorBrewer` - Color palettes for visualizations (optional, has fallback)

Install with:
```R
install.packages("RColorBrewer")
```

### tracker.R (Original):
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

---

## 🔄 Migration Guide: Original → Refactored

### Why Migrate?

The refactored version fixes multiple brittleness issues:

| Issue | Original | Refactored | Benefit |
|-------|----------|------------|---------|
| Adding weeks | Copy 35 lines | Add 5-6 lines | -85% effort |
| Column access | Hard-coded indices | Column names | No silent breaks |
| Error messages | None | Detailed validation | Clear failures |
| Scoring config | Edit function | Edit config | Easy adjustments |
| Special cases | Scattered logic | Centralized | Easier to understand |

### Quick Migration (21 minutes)

1. **Backup original**: `cp tracker.R tracker.R.bak`
2. **Review refactored**: Read first 150 lines of `tracker_refactored.R`
3. **Copy week data**: Copy your episode results into `WEEKS_DATA`
4. **Test**: Run script with Season 11 data, verify scores match
5. **Deploy**: Switch to refactored version

### Gradual Migration (41 minutes over 5 phases)

If you prefer lower risk, follow these 5 phases (details in [REFACTORING_COMPARISON.md](REFACTORING_COMPARISON.md)):

**Phase 1**: Add configuration variables to original  
**Phase 2**: Add validation functions  
**Phase 3**: Extract helper functions  
**Phase 4**: Create WEEKS_DATA list  
**Phase 5**: Deploy refactored version  

---

## 📋 Version Comparison

### tracker.R (Original)
- ✅ Works well for Season 11
- ✅ Familiar structure
- ✅ No new learning curve
- ❌ 13 × 35-line blocks (high duplication)
- ❌ Hard-coded column indices (fragile)
- ❌ No input validation
- ❌ No error messages

### tracker_refactored.R (New)
- ✅ Data-driven design (easy to extend)
- ✅ Comprehensive validation
- ✅ Clear error messages
- ✅ Reusable functions
- ✅ Automatic calculations
- ✅ Configuration-driven scoring
- ✅ Ready for Season 12+
- ⚠️ Requires understanding data structure

---

## 📚 Additional Documentation

For more detailed information, see:

- **[QUICK_REFERENCE.md](QUICK_REFERENCE.md)** - 10 issues & solutions at a glance
- **[BRITTLENESS_ANALYSIS.md](BRITTLENESS_ANALYSIS.md)** - Deep dive into brittleness issues
- **[REFACTORING_COMPARISON.md](REFACTORING_COMPARISON.md)** - Side-by-side code examples
- **[README_ANALYSIS.md](README_ANALYSIS.md)** - Complete documentation index

---

## 💡 Tips & Tricks

### Refactored Version Tips:

1. **Copy-paste from previous season**: Just update `WEEKS_DATA` with new episode results
2. **Test incrementally**: Add a few weeks at a time, run script, verify scores
3. **Use clear names**: Include episode descriptions in comments
4. **Track special cases**: Keep notes on ties/double saves for reference
5. **Version control**: Commit `WEEKS_DATA` changes separately from code changes

### Original Version Tips:

1. **Keep consistent**: Use same variable naming convention across weeks
2. **Watch column references**: Verify `[,2]` and `[,3]` haven't shifted
3. **Test frequently**: Check scores after each week manually
4. **Document changes**: Comment on special case logic
5. **Backup often**: Save `tracker.R` before major edits

---

## 🆘 Troubleshooting

### "Queen not found in predictions"
Check queen name spelling and capitalization against:
- CSV file (look for extra spaces)
- `tops` vector (must match exactly)
- `bottoms` vector (must match exactly)

### "Missing 'What is your name?' column"
Ensure first column is named exactly: `What is your name?`  
(Email column was removed - if present, file wasn't processed correctly)

### "Column not found" (refactored version)
CSV structure doesn't match expectations. Check:
- First column is participant names
- Following columns are predictions
- No completely empty rows

### Script runs but scores are wrong
Verify:
1. `tops` vector starts with the actual winner (not a tie)
2. `bottoms` vector starts with the eliminated queen
3. Queen names match exactly (case-sensitive, no extra spaces)
4. Special case flags (`tie`, `double_save`) are correct

---

## Notes

- Participants who join late can be assigned an averaged score from their weeks of participation
- Both versions support single-season tracking
- The refactored version is designed for multi-season use with minimal changes
- Comments in both scripts indicate possible TODOs (e.g., improved sum aggregation for final totals)
- For detailed brittleness analysis and improvements, see [BRITTLENESS_ANALYSIS.md](BRITTLENESS_ANALYSIS.md)
