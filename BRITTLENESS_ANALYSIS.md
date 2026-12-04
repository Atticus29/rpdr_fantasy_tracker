# Brittleness Analysis: tracker.R

## Overview
The current `tracker.R` script is brittle and difficult to maintain due to tight coupling to data structures, repetitive code, and manual configuration. This document outlines the issues and recommended improvements.

---

## Critical Brittleness Issues

### 1. **Hard-Coded Column Indices** ⚠️ CRITICAL
**Problem**: The script uses numeric column references (`[,1]`, `[,2]`, etc.) instead of column names.

**Why it's brittle**:
- If CSV column order changes, the script breaks silently
- If new columns are added to the CSV, indices shift
- Error messages are unhelpful (e.g., "column 15 not found")

**Current affected lines**:
- `currentData[,1]` - Participant names (24 times)
- `currentData[,2]` - Winner predictions (1 time)
- `currentData[,ncol(currentData)]` - Last column (3 times)
- `currentData[,ncol(currentData)-(i-1)]` - Bottom placement columns

**Example of failure**:
```R
# If someone accidentally adds a column at the beginning:
# CSV: Email,Name,Winner,2nd,3rd,...
# Script will read the wrong columns and produce incorrect scores
```

**Solution**: Use `currentData[, "column_name"]` syntax or extract columns by name at the start.

---

### 2. **Manual Week-by-Week Replication** ⚠️ CRITICAL
**Problem**: Each week requires copy-pasting and manually editing ~35 lines of code.

**Current pattern** (repeated 13 times):
```R
##########
##Week N##
##########
fileName = "N_s11_responses_*.csv"
data = read.csv(file = paste0(baseDir, fileName), ...)
currentData = data
currentScores = c(rep(0, nrow(currentData)))
tops = c("Queen1", "Queen2", ...)
bottoms = c("Queen1", "Queen2", ...)
wkNScores = calculateNewScores(currentData, currentScores, tops, bottoms, ...)
scoreTable = rbind(wk1Scores, wk2Scores, ..., wkNScores)
...
barplot(scoreTable, ...)
text(...)
```

**Why it's brittle**:
- Copy-paste errors are easy (wrong variable names, missing scores)
- Accidental typos in week numbers
- Hard to modify logic for all weeks at once
- Y-axis limits need manual adjustment

**Risk examples**:
- Week 8 accidentally used `wk7Scores` instead of `wk8Scores`
- Week 13 uses wrong `wkNScores` variable name
- Y-axis limits cause labels to go off-screen

**Solution**: Replace with a loop-based approach using a list or data structure to track weekly data.

---

### 3. **Scoring Logic Tightly Coupled to Function** 🔴 MODERATE
**Problem**: Point values (3, 2, 1) are hard-coded inside `calculateNewScores()`.

**Current hard-coded values**:
```R
currentScores [...] + 3   # Correctly predicted loser
currentScores [...] + 2   # Correctly predicted winner
currentScores [...] + 1   # Predicted other bottom/top
```

**Why it's brittle**:
- Can't easily adjust scoring rules without editing function code
- If scoring rules change season-to-season, must refactor
- No way to document or override defaults per episode

**Solution**: Move point values to configuration variables at the top of the script.

---

### 4. **No Input Validation** 🔴 MODERATE
**Problem**: The script assumes CSV files are perfectly formatted and doesn't validate data.

**What could go wrong**:
- Queen names with extra spaces won't match (e.g., "Brooke Lynn Hytes" vs "Brooke Lynn Hytes ")
- Missing or empty predictions
- Mismatched `tops` and `bottoms` vectors vs actual queen count
- CSV file not found (read.csv fails silently in some cases)

**Example failure**:
```R
tops = c("Brooke Lynn Hytes", "A'keria Chanel Davenport")
# But CSV contains "Brooke Lynn Hytes " (trailing space)
# No points awarded, no error message
```

**Solution**: Add validation checks after reading each CSV and before scoring.

---

### 5. **Hard-Coded Paths and File Names** 🟡 LOW-MEDIUM
**Problem**: Directory paths and file naming patterns are hard-coded throughout.

**Current state**:
```R
baseDir = "/Users/mf/Desktop/rpdr_fantasy_score_tracker/"
fileName = "1_s11_responses.csv"
# File access: paste0(baseDir, fileName)
```

**Why it's brittle**:
- Won't work on different computers
- If directory structure changes, script breaks
- Hard to process new seasons with different naming conventions

**Solution**: Move to configuration section or use `here::here()` package for relative paths.

---

### 6. **Visualization Code Repetition** 🟡 LOW-MEDIUM
**Problem**: Barplot and labeling code is repeated for every week with slight modifications.

**Repeated code** (~12 lines per week × 13 weeks):
```R
colorRampFunction = colorRampPalette(brewer.pal(12, "Paired"))
darkcols <- colorRampFunction(nrow(data)*2)
scoreTable = rbind(wk1Scores, wk2Scores, ..., wkNScores)
colnames(scoreTable) = currentData[, 1]
x = barplot(scoreTable, ylab = "Score", xaxt = "n", las = 2, col = darkcols, ylim = c(0, N))
text(cex = 1, x = x, y = -offset, currentData[, 1], xpd = TRUE, srt = 90)
```

**Why it's brittle**:
- Y-axis limits need manual tweaking
- Label offsets must be recalculated
- If color scheme changes, must update all 13 blocks
- Hard to export multiple plot formats

**Solution**: Extract into a reusable plotting function.

---

### 7. **Magic Numbers Throughout** 🟡 LOW-MEDIUM
**Problem**: Unexplained numeric constants make the code hard to understand.

**Examples**:
```R
c(rep(0, nrow(currentData)))        # Why all zeros?
wk1Scores = c(wk1Scores, 2.75)      # Where does 2.75 come from?
ylim = c(0, 50)                     # Why 50?
y = -1.3                            # Why this offset?
ncol(currentData) - (i - 1)         # Confusing index math
```

**Solution**: Replace with named constants with explanatory comments.

---

### 8. **No Modularity or Reusability** 🟡 LOW-MEDIUM
**Problem**: The entire script is procedural with no functions for common tasks.

**Missing functions**:
- Read and validate a week's predictions
- Plot scores across weeks
- Aggregate and export results
- Handle special cases (ties, double saves) cleanly

**Why it's brittle**:
- Can't reuse logic for new seasons
- Hard to test individual components
- Changes require manual updates in multiple places

**Solution**: Refactor into well-defined functions with clear inputs/outputs.

---

### 9. **Column Offset Calculations Are Implicit** 🔴 MODERATE
**Problem**: The relationship between column position and prediction ranking is assumed but not documented.

**Current assumption**:
```
Column 1: Name
Column 2: 1st place prediction
Column 3: 2nd place prediction
...
Column N: (N-1)th place prediction
```

**Why it's brittle**:
- If a new column is inserted, all offset calculations break
- No validation that the CSV structure matches expectations
- Error messages don't explain what went wrong

**Solution**: Extract column indices dynamically or validate structure at startup.

---

### 10. **Special Case Handling Is Scattered** 🟡 LOW-MEDIUM
**Problem**: Logic for ties and double saves is embedded in the main function with limited flexibility.

**Current approach**:
```R
calculateNewScores(..., isThereATie = FALSE, howManyPeopleTied = 1, isThereADoubleSave = FALSE)
```

**Why it's brittle**:
- Adding new special cases requires editing the function
- Complex nested if/else logic is hard to follow
- Can't easily define special cases per episode

**Solution**: Separate special case handling or use a configuration-driven approach.

---

## Summary Table

| Issue | Severity | Impact | Effort to Fix |
|-------|----------|--------|---------------|
| Hard-coded column indices | CRITICAL | Silent data corruption | Medium |
| Week-by-week duplication | CRITICAL | Copy-paste errors | High |
| Hard-coded scoring rules | MODERATE | Inflexible scoring | Low |
| No input validation | MODERATE | Runtime errors | Medium |
| Hard-coded paths | LOW-MEDIUM | Portability issues | Low |
| Visualization repetition | LOW-MEDIUM | Maintenance burden | Medium |
| Magic numbers | LOW-MEDIUM | Code readability | Low |
| No modularity | LOW-MEDIUM | Poor reusability | High |
| Implicit column offsets | MODERATE | Silent failures | Medium |
| Scattered special cases | LOW-MEDIUM | Complexity | Medium |

---

## Recommended Refactoring Priority

### Phase 1: Stability (Fixes Critical Issues)
1. Use column names instead of indices
2. Add input validation
3. Create configuration section for hard-coded values

### Phase 2: Maintainability (Reduces Duplication)
4. Extract reusable functions
5. Implement week-by-week loop
6. Create plotting helper function

### Phase 3: Flexibility (Improves Usability)
7. Externalize special case configuration
8. Add error messages and logging
9. Create configuration file format (YAML/JSON)

### Phase 4: Polish (Nice-to-Haves)
10. Unit tests
11. Documentation
12. Export functionality

---

## Quick Wins (Easy, High Impact)

1. **Define configuration at top** (~5 min):
   ```R
   # Configuration
   POINTS_LOSER <- 3
   POINTS_WINNER <- 2
   POINTS_BOTTOM_PLACEMENT <- 1
   POINTS_TOP_PLACEMENT <- 1
   BASE_DIR <- "/path/to/data"
   ```

2. **Add input validation** (~10 min):
   ```R
   validateWeekData <- function(data, tops, bottoms) {
     # Check column names exist
     # Check queen names match
     # Return errors if invalid
   }
   ```

3. **Replace magic numbers** (~5 min):
   ```R
   # Instead of: c(rep(0, nrow(currentData)))
   initializeScores <- function(nParticipants) {
     c(rep(0, nParticipants))
   }
   ```

---

## Full Refactoring Approach

A comprehensive refactor would look like:

```R
# 1. Configuration & Constants
source("config.R")  # or define inline

# 2. Helper Functions
validateData()
calculateScores()
plotResults()
aggregateWeeks()

# 3. Main Loop
weeks <- list(
  list(file = "1_s11.csv", tops = c(...), bottoms = c(...)),
  list(file = "2_s11.csv", tops = c(...), bottoms = c(...)),
  ...
)

results <- list()
for (week in weeks) {
  data <- readData(week$file)
  scores <- calculateScores(data, week$tops, week$bottoms)
  results[[week]] <- scores
}

# 4. Visualization & Export
plotCumulativeScores(results)
exportResults(results)
```

This approach would:
- ✅ Eliminate column index brittleness
- ✅ Reduce code from 427 to ~150 lines
- ✅ Make adding new weeks trivial (1-2 lines)
- ✅ Enable easy testing and modification
- ✅ Improve readability and maintainability
