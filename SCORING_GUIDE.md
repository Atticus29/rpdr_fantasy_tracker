# RPDR Fantasy Tracker - Scoring Guide

## Overview

The RPDR Fantasy Tracker uses a prediction-based scoring system where participants earn points by correctly predicting the outcomes of RuPaul's Drag Race episodes. Points accumulate throughout the season, and the person with the highest cumulative score at the end wins.

**Key Principle:** Scoring rewards accuracy in predicting both winners (who will be in the top/lip sync) and losers (who will be in the bottom/eliminated).

---

## Base Scoring System

### Standard Point Values

| Prediction Type | Scenario | Points |
|---|---|---|
| **Eliminated Queen** | Correctly predict which queen is eliminated (bottom 2) | 3 points |
| **Loser in Bottom (Double Save)** | Predict queen in bottom when both are saved* | 1 point |
| **Winner** | Correctly predict the winning queen | 2 points |
| **Other Bottom Queen** | Predict another queen in bottom (not eliminated) | 1 point each |
| **Other Top Queen** | Predict another queen in top (not winner) | 1 point each |

**Standard Bottom 2:** When one queen is eliminated, predictors earn full points for correctly identifying the eliminated queen.

**Double Save:** When both queens in the bottom are saved (no elimination), predictors earn reduced points (1 instead of 3).

---

## How Scoring Works in Practice

### Step 1: Initial Predictions

Each week, participants make predictions in a CSV file with this structure:

| What is your name? | Winner | Top 2 | Top 3 | Bottom 1 | Bottom 2 |
|---|---|---|---|---|---|
| Alice | Queen A | Queen B | Queen C | Queen D | Queen E |
| Bob | Queen A | Queen C | Queen D | Queen B | Queen E |
| Carol | Queen B | Queen A | Queen D | Queen C | Queen E |

### Step 2: Episode Results Are Recorded

After the episode airs, actual results are documented:

```
Tops:    Queen A, Queen C, Queen D
Bottoms: Queen B, Queen E
Eliminated: Queen B
```

### Step 3: Points Are Calculated

For each participant, the tracker compares their predictions to actual results:

**Alice's Score for This Week:**
- Winner prediction (Queen A) = **Correct** → +2 points
- Top 2 prediction (Queen B) = Incorrect (was bottom) → 0 points
- Top 3 prediction (Queen C) = **Correct** (was in top) → +1 point
- Bottom 1 prediction (Queen D) = Incorrect (was in top) → 0 points
- Bottom 2 prediction (Queen E) = **Correct** → +1 point
- **Week Total: 4 points**

**Bob's Score for This Week:**
- Winner prediction (Queen A) = **Correct** → +2 points
- Top 2 prediction (Queen C) = **Correct** (was in top) → +1 point
- Top 3 prediction (Queen D) = **Correct** (was in top) → +1 point
- Bottom 1 prediction (Queen B) = **Correct** (was eliminated) → +3 points
- Bottom 2 prediction (Queen E) = **Correct** → +1 point
- **Week Total: 8 points** ✨

**Carol's Score for This Week:**
- Winner prediction (Queen B) = Incorrect (bottom, eliminated) → 0 points
- Top 2 prediction (Queen A) = **Correct** (was winner) → +1 point
- Top 3 prediction (Queen D) = **Correct** (was in top) → +1 point
- Bottom 1 prediction (Queen C) = Incorrect (was in top) → 0 points
- Bottom 2 prediction (Queen E) = **Correct** → +1 point
- **Week Total: 3 points**

### Step 4: Cumulative Tracking

After each episode, scores accumulate:

| Participant | Week 1 | Week 2 | Week 3 | Cumulative |
|---|---|---|---|---|
| Alice | 4 | 5 | 6 | **15** |
| Bob | 8 | 7 | 5 | **20** |
| Carol | 3 | 4 | 7 | **14** |

The cumulative total grows throughout the season, with the leader potentially changing each week.

---

## Special Cases

### Case 1: Tied Winners

**Scenario:** Two queens tied for the highest score and both won the lip sync.

**Scoring Impact:**
- Participants earn +2 points if they predicted **either** of the winning queens
- Both queens are treated as correct predictions
- Participants who predicted at least one correct winner get full credit

**Example:**
```
Tops: Queen A (tied), Queen B (tied), Queen C, Queen D
Participant predicted: Winner = Queen A, Top 2 = Queen B
Result: +2 points (correctly predicted at least one tied winner)
```

### Case 2: Double Save

**Scenario:** Both queens in the bottom 2 survive elimination (both lip syncs were won, or they both lip synced together).

**Scoring Impact:**
- Correctly predicting an eliminated queen = **1 point instead of 3**
- Correctly predicting other bottom placements = +1 point (normal)
- Other top/bottom placements = +1 point (normal)

**Example:**
```
Actual Results:
Bottoms: Queen A, Queen B (both saved)
Participant predictions:
- Bottom 1: Queen A → +1 point (instead of 3)
- Bottom 2: Queen B → +1 point
- If they predicted other bottom placements: +1 point each
```

This rule prevents participants from getting heavily penalized for unpredictable outcomes where elimination doesn't occur.

### Case 3: Large Bottom Groups

**Scenario:** More than 2 queens are in the bottom (or bottom 3+ group).

**Scoring:**
- First person (eliminated): +3 points if correct
- Other bottom members: +1 point each if correct
- Not in bottom/top: 0 points

**Example:**
```
Actual: Bottom 2 = Queen A (eliminated), Queen B, Queen C, Queen D, Queen E, Queen F
Participant predicted: Bottom 1 = Queen A, Bottom 2 = Queen C
Score:
- Bottom 1 (Queen A) = +3 points (correct elimination)
- Bottom 2 (Queen C) = +1 point (correctly in bottom group)
```

---

## Scoring Throughout the Season

### Early Weeks (Weeks 1-3)

- **Characteristics:** More unpredictable, full cast still competing
- **Strategy:** Harder to predict accurately; most participants score similarly
- **Points per week:** Typically 3-6 points

**Example Distribution (Week 1 of 13):**
```
Participant A: 4 points
Participant B: 5 points
Participant C: 3 points
Participant D: 4 points
Average: ~4 points per person
```

### Mid-Season (Weeks 4-10)

- **Characteristics:** Patterns emerge, fan favorites clearer, competition tightens
- **Strategy:** More predictable; skilled predictors start pulling ahead
- **Points per week:** Typically 5-8 points

**Example Distribution (Week 7 of 13):**
```
Participant A: 8 points (now leading)
Participant B: 6 points
Participant C: 5 points
Participant D: 4 points
Average: ~5.75 points per person
Skill gap widens
```

### Late Season (Weeks 11-13)

- **Characteristics:** Strongest queens remaining, production challenges may affect outcomes, finale is unpredictable
- **Strategy:** Final weeks determine champion; finale often reshuffles rankings
- **Points per week:** Typically 4-7 points (finale may score differently)

**Example Distribution (Week 12 of 13):**
```
Participant A: 6 points (still leading: 48 total)
Participant B: 7 points (closing gap: 46 total)
Participant C: 5 points (behind: 41 total)
Participant D: 5 points (behind: 38 total)
Average: ~5.75 points per person
Final week could shift rankings
```

### Finale Dynamics

The finale is often unpredictable because:
- Multiple lip syncs with different formats
- Sudden twists or format changes
- Difficult to predict final outcomes
- Could significantly shift final rankings

---

## Understanding Cumulative Scoring

### Why Cumulative Points Matter

1. **Consistency Wins:** Early accuracy matters, but week-to-week consistency builds an insurmountable lead
2. **Catch-Up Window:** A participant can catch up with strong weeks, but must maintain it
3. **Strategy:** Some participants might take bigger risks late in the season

### Score Trajectory Example (Hypothetical Season)

```
Week  | Alice | Bob | Carol | Leading Participant
------|-------|-----|-------|---------------------
1     | 4     | 8   | 3     | Bob (8)
2     | 9     | 15  | 7     | Bob (15)
3     | 15    | 20  | 14    | Bob (20)
4     | 20    | 24  | 19    | Bob (24)
5     | 26    | 29  | 24    | Bob (29)
6     | 31    | 35  | 30    | Bob (35)
7     | 39    | 40  | 35    | Bob (40)
8     | 46    | 46  | 40    | Tied (46)
9     | 52    | 51  | 47    | Alice (52) ← Overtakes!
10    | 58    | 56  | 54    | Alice (58)
11    | 63    | 61  | 59    | Alice (63)
12    | 68    | 68  | 65    | Tied (68) ← Bob catches back up
13    | 74    | 75  | 72    | Bob (75) ← Final winner
```

This shows how leaders can change throughout the season based on weekly performance.

---

## Tips for Understanding Your Score

### Why Your Score Changed This Week

**You gained points when you:**
- Predicted the winner correctly
- Predicted the eliminated queen correctly
- Predicted other queens in the top or bottom correctly

**You didn't gain points when you:**
- Predicted queens who weren't in top or bottom
- Predicted the wrong placements for participants
- In double-save scenarios, gained fewer points (1 instead of 3) for eliminated predictions

### Common Scoring Scenarios

| You Predicted | Actually | Points | Why |
|---|---|---|---|
| Queen A for winner | Queen A won | +2 | Direct hit |
| Queen A for winner | Queen A in top (not won) | +1 | Partial credit |
| Queen A for bottom 1 | Queen A eliminated | +3 | Direct hit |
| Queen A for bottom 1 | Queen A in top | 0 | Completely wrong |
| Queen A for bottom 1 | Queen A in bottom 2 (not eliminated, double save) | +1 | Reduced credit |
| Queen A for top | Queen A won | +1 | Partial credit (not direct prediction) |

### Why Someone's Score Might Seem Higher Than Yours

**Possible reasons:**
1. They predicted the eliminated queen correctly (3 points per week)
2. They predicted winners more accurately (2 points compound over season)
3. They've been consistent across multiple weeks
4. They correctly predicted multiple top/bottom placements in one week

**Someone who gets 5-6 points/week will beat someone who gets 3-4 points/week because of compounding.**

---

## Score Customization (Advanced)

The refactored version allows customization of point values. If modified, all standard point values can change:

```r
SCORING_CONFIG <- list(
  loser_eliminated = 3,       # Adjust this value
  loser_non_double_save = 3,  # Adjust this value
  loser_double_save = 1,      # Adjust this value
  winner = 2,                 # Adjust this value
  bottom_placement = 1,       # Adjust this value
  top_placement = 1           # Adjust this value
)
```

**Common Customizations:**
- Increase `winner` to 3 or 4 to reward winner accuracy more
- Increase `loser_eliminated` to 5 to make bottom predictions worth more
- Adjust to emphasize different aspects of prediction skill

---

## Frequently Asked Questions

### Q: Why do some people have different point totals for the same week?

**A:** Different people made different predictions. Each prediction is scored individually against actual results. Someone who correctly predicted the eliminated queen (+3) will score higher than someone who didn't.

### Q: Can my score go down?

**A:** No, scores only increase or stay the same. Each week you earn zero or more points, and they accumulate. Previous week's points are never removed.

### Q: What if someone didn't submit predictions for a week?

**A:** Their score for that week is 0 (or they're marked as not participating that week). Their cumulative score only reflects weeks they participated in.

### Q: Why do I get 1 point instead of 3 for a bottom prediction?

**A:** This likely occurred during a double-save week where both queens in the bottom 2 were saved. The reduced point value (1 instead of 3) reflects the unpredictable nature of this outcome.

### Q: How is the final ranking determined?

**A:** Rankings are based on cumulative score after all weeks. If two people have the same total score, they're shown as tied at that rank position.

---

## Season-End Report

At the end of the season, the tracker provides:

1. **Final Scores:** Total points accumulated
2. **Rankings:** Rank position (1st, 2nd, etc.)
3. **Statistics:**
   - Weeks Played: How many weeks they participated
   - Average Score: Points per week (Final Score ÷ Weeks Played)
4. **Visualizations:** Bar chart showing cumulative scores by participant and week

The person with the highest final score wins the season!

---

## Technical Details

### How Scores Are Calculated in the Code

The `calculateNewScores()` function in the tracker follows this order:

1. **Bottom/Elimination Points**
   - Check if predicted loser matches actual first bottom queen
   - Award 3 points (or 1 if double save)

2. **Winner Points**
   - Check if predicted winner matches actual winner(s)
   - Award 2 points

3. **Secondary Bottom Points**
   - Check if predicted losers match other bottom queens
   - Award 1 point each

4. **Secondary Top Points**
   - Check if predicted tops match other top queens
   - Award 1 point each

All points are added to the running total for that participant.

### Name Matching

The system normalizes all queen names (removes extra spaces, converts to lowercase) to handle common data entry errors like:
- "queen a" vs "Queen A"
- "Queen A " (trailing space) vs "Queen A"
- Different capitalization styles

This ensures predictions are matched correctly even with minor formatting differences.

---

## Questions or Issues?

Refer to the main [USAGE.md](USAGE.md) for how to use the tracker, or see [BRITTLENESS_ANALYSIS.md](BRITTLENESS_ANALYSIS.md) for technical details about how the system handles data.

For detailed refactoring information and version history, see [REFACTORING_COMPARISON.md](REFACTORING_COMPARISON.md).
