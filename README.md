# Probability Under the Hood

Simulate three classic probability puzzles in R — interactive CLI with configurable parameters and comparisons against theoretical values.

---

## Simulations

### 1. Monty Hall Problem
Based on the TV game show *Let's Make a Deal*:
- 3 doors — one hides a car, two hide goats
- The host reveals a goat behind a door you did not pick
- You choose to **stay** or **switch**
- Both the car position and your initial pick are fully randomised
- Results are compared to the theoretical 33.3% (stay) vs 66.7% (switch)

### 2. Lotto (6 from 49)
Simulates the classic lottery draw:
- Enter your 6 lucky numbers (1–49)
- The simulation runs N draws and counts how often you match 2, 3, 4, 5, or 6 numbers
- Observed frequencies are compared against exact theoretical probabilities

### 3. Collector's Problem (Coupon Collector)
How many purchases does it take to collect all N distinct items?
- Set the number of distinct items N
- Set a base probability p (0 < p ≤ 1) to model biased or failed draws
- Outputs mean, median, min, max, and standard deviation across all runs
- Includes an ASCII histogram of the distribution

---

## Usage

Run the script in R or RStudio:

```r
source("Probability_Under_The_Hood.R")
```

An interactive menu will appear — choose a simulation, enter your parameters, and view the results.

**Requirements:** Base R only — no packages needed.

---

## Example Output

```
-----------------------------------------------------------
-----------------------------------------------------------
  MONTY HALL PROBLEM  (Let's Make a Deal)
-----------------------------------------------------------
-----------------------------------------------------------

How many games to simulate? (e.g. 10000): 10000

-----------------------------------------------------------
-----------------------------------------------------------
  RESULTS after 10,000 games

  Wins by STAYING:              3,334  ( 33.3%)
  Wins by SWITCHING:            6,666  ( 66.7%)
-----------------------------------------------------------
-----------------------------------------------------------

  Theoretical values:  STAY ≈ 33.3%  |  SWITCH ≈ 66.7%
```

---

## Author

Yashaswini Sandeep
