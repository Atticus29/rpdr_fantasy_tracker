# RPDR Fantasy Tracker - Scoring Guide

## Overview

The RPDR Fantasy Tracker uses a **ranking-based scoring system** where participants cast their votes **once at the beginning of the season**. Throughout the season, as queens are eliminated, they are removed from each participant's ranking, but the **order of remaining queens is preserved**.

**Key Principle:** You vote for how many wins you think each queen will accumulate over the entire season (or who you think will win). After each episode, queens are eliminated and dropped from the rankings.

**Optional Mid-Season Re-Vote:** The group can agree to hold a mid-season re-vote if desired, allowing participants to adjust their predictions.

---

## How the System Works

### The Voting Process

#### Initial Season Ranking (Before Episode 1)

Before the season begins, each participant submits a **ranked list of all competing queens**. This list represents your prediction of which queens will have the most wins by season's end.

**Example Initial Ranking:**
```
Rank | Participant: Alice
-----|-------------------
1    | Queen A
2    | Queen B
3    | Queen C
4    | Queen D
5    | Queen E
6    | Queen F
```

This ranking is submitted once and stays relatively stable. The only change occurs when queens are eliminated.

#### What "Most Wins" Means

You can interpret your ranking in two ways:
- **Wins-Based:** Which queen will have the most challenge wins by the end?
- **Victory-Based:** Which queen will actually win the entire season?

Both are valid interpretations. Your group should agree on which approach makes sense for your league.

#### Elimination and Ranking Preservation

As each episode airs and queens are eliminated, they are **removed from your ranking**, but the **order of remaining queens is preserved**.

**Example:**
```
After Episode 2 (Queen F eliminated):
Rank | Participant: Alice
-----|-------------------
1    | Queen A
2    | Queen B
3    | Queen C
4    | Queen D
5    | Queen E
     | Queen F ← ELIMINATED (removed from ranking)
```

**After Episode 5 (Queen C eliminated):**
```
Rank | Participant: Alice
-----|-------------------
1    | Queen A
2    | Queen B
3    | Queen D
4    | Queen E
     | Queen C ← ELIMINATED (removed)
     | Queen F ← ELIMINATED (removed)
```

The relative order never changes — Queen A remains at #1, Queen B at #2, etc. Eliminated queens are simply removed from view.


## Base Scoring System

### Standard Point Values

| Placement | Scenario | Points |
|---|---|---|
| **1st in Your Ranking** | Queen in position #1 had the most wins/won | 10 points |
| **2nd in Your Ranking** | Queen in position #2 had the most wins/won | 7 points |
| **3rd in Your Ranking** | Queen in position #3 had the most wins/won | 5 points |
| **4th in Your Ranking** | Queen in position #4 had the most wins/won | 3 points |
| **5th+ in Your Ranking** | Queen in position #5+ had the most wins/won | 1 point |

**Note:** Point values may vary depending on your group's configuration. The key concept is that having the correct queen in a higher ranking position earns more points.

---

## Understanding the System

### Why This System Works

1. **Consistency:** You're not trying to predict week-by-week chaos. You're making one informed prediction about the season's outcome.

2. **Simplicity:** One vote at the start, one score at the end. No weekly adjustments or complex calculations.

3. **Strategic Thinking:** Players must consider the full season arc: Who has the strongest track record going in? Who is most likely to maintain a winning streak? Who is production's likely favorite?

4. **Fairness:** Everyone votes with the same information before anything happens.

---

## Special Cases

### Case 1: Multiple Queens with Tied Win Counts

**Scenario:** Two or more queens finish with the exact same number of wins.

**Scoring Impact:**
- If your top-ranked queen is one of the tied queens, you receive the highest points
- If multiple of your high-ranked queens are tied, the highest one wins the points
- Your score reflects that your ranking correctly identified one of the winning queens

**Example:**
```
Your Ranking: 1. Queen A, 2. Queen B, 3. Queen C

Actual Result: Queen A and Queen B both tied with 3 wins each

Your Score: Points for having Queen A in position #1 
(This is considered a "win" for your prediction)
```

### Case 2: Mid-Season Re-Vote (Optional)

**Scenario:** After several eliminations, your group decides to hold a re-vote and update rankings.

**Process:**
1. Determine the re-vote point in the season (usually mid-way)
2. All participants submit updated rankings of remaining queens
3. The re-vote becomes the basis for final scoring (not the original vote)
4. Scoring works the same way: points based on where the winning queen ranked in your re-vote

**Example:**
```
Original Vote (Week 1):
1. Queen A, 2. Queen B, 3. Queen C, 4. Queen D, 5. Queen E, 6. Queen F

Mid-Season Re-Vote (Week 7, after C and F eliminated):
1. Queen A, 2. Queen B, 3. Queen D, 4. Queen E

Final Scoring: Based on re-vote rankings
```

This option is recommended if the season has major surprises or upsets early on.

---

## Frequently Asked Questions

### Q: What if I rank a queen who gets eliminated early?

**A:** Your ranking order is still preserved. When they're eliminated, they're removed from view, but it doesn't affect your score. Only the placement of the actual winning queen matters.

**Example:**
```
Your Ranking: 1. Queen Z (eliminated Ep 2), 2. Queen A

Final Result: Queen A had most wins

Your Score: Points for Queen A being in position #2
(Queen Z's elimination doesn't penalize you)
```

### Q: Can I change my vote during the season?

**A:** Only if the group organizes an official mid-season re-vote. Otherwise, your vote stands as submitted.

### Q: What if my top-ranked queen doesn't have the most wins?

**A:** You get points based on where the actual winning queen ranks in your list. The farther down they are, the fewer points you earn. This is why strategic ranking matters!

**Example:**
```
Your Ranking: 1. Queen A, 2. Queen B, 3. Queen C

Actual: Queen C had the most wins

Your Score: Fewer points than someone who ranked Queen C first
```

### Q: How is the final ranking determined?

**A:** Rankings are based on points earned at the end of the season. The person whose prediction was closest (highest-ranked correct queen) wins the season.

### Q: What if two people picked the same #1 queen?

**A:** They both get the same points for that position. If that queen turns out to be correct, they tie. This can incentivize creative, contrarian picks!

---

## Season-End Report

At the end of the season, the tracker provides:

1. **Final Scores:** Total points earned based on predictions
2. **Rankings:** Rank position (1st, 2nd, etc.)
3. **Statistics:**
   - Your Prediction: Which queen you ranked highest
   - Actual Winner: Which queen had the most wins
   - Accuracy: How close your ranking was to the actual outcome
4. **Visualizations:** Summary showing all participants' predictions vs. actual results

The person with the highest score wins the season!

---

## Technical Details

### How Scores Are Calculated

The scoring system:

1. **Identifies the winning queen** (most wins or season winner, depending on your format)

2. **Finds that queen in each participant's ranking**

3. **Awards points based on position:**
   - Position 1 = highest points
   - Position 2 = fewer points
   - Position 3 = even fewer
   - And so on...

4. **Handles eliminations:** Eliminated queens are excluded from scoring considerations (they can't win if they're eliminated)

5. **Declares winner:** Highest score wins the season

### Preservation of Ranking Order

The system preserves your original ranking order throughout the season. When queens are eliminated:
- They're marked as eliminated
- They're removed from the display
- But the numeric order of remaining queens never changes

**Example in code:**
```
Original: [Queen A, Queen B, Queen C, Queen D, Queen E]
After Queen B eliminated: [Queen A, Queen C, Queen D, Queen E]
                          (positions 1, 3, 4, 5 from original)
After Queen D eliminated: [Queen A, Queen C, Queen E]
                          (positions 1, 3, 5 from original)
```

This ensures the system is robust and transparent — you can always trace back to your original votes.

---

## Tips for Voting Successfully

### Strategy Considerations

1. **Consider Track Record:** Who has consistently been in the top?
2. **Think Long-term:** Who might be production's favorite for a potential crown?
3. **Assess Chemistry:** Does this person have strong storyline positioning?
4. **Look at Age/Tenure:** Is this someone's first time or a returning queen?
5. **Trust Your Gut:** You're making a season-long prediction, not a weekly guess

### Common Voting Mistakes

- **Overthinking:** Don't second-guess your initial instincts
- **Recency Bias:** Don't rank someone first because they won week 1 (pacing matters!)
- **Popularity vs. Actual:** Don't confuse fan favorite with likely winner
- **Ignoring Production:** Consider editing and storyline hints

---

## Notes on Implementation

- **Email anonymization:** All participant information is anonymized in tracking CSVs for privacy
- **Data preservation:** Your rankings are recorded once and preserved throughout the season
- **Transparency:** The tracker shows all rankings and final calculations clearly
- **Flexibility:** Works with any number of participants and queens

For more details on using the tracker, see [USAGE.md](USAGE.md).

For technical implementation details, see [BRITTLENESS_ANALYSIS.md](BRITTLENESS_ANALYSIS.md) or [REFACTORING_COMPARISON.md](REFACTORING_COMPARISON.md).
