# =============================================================================
#  PROBABILITY SIMULATIONS
#  Three classic probability puzzles: Monty Hall | Lotto | Collector's Problem
# =============================================================================

# ── Helper ────────────────────────────────────────────────────────────────────
cat_line <- function(...) cat(paste0(..., "\n"))
sep      <- function(char = "─", n = 60) cat_line(strrep(char, n))
banner   <- function(title) {
  sep("═")
  cat_line("  ", title)
  sep("═")
}

ask_int <- function(prompt, min = 1, max = Inf) {
  repeat {
    cat(prompt)
    val <- suppressWarnings(as.integer(readLines(con = stdin(), n = 1)))
    if (!is.na(val) && val >= min && val <= max) return(val)
    cat_line("  ✗  Please enter a whole number between ", min,
             if (is.finite(max)) paste0(" and ", max) else "", ".")
  }
}

ask_yn <- function(prompt) {
  repeat {
    cat(paste0(prompt, " [y/n]: "))
    ans <- tolower(trimws(readLines(con = stdin(), n = 1)))
    if (ans %in% c("y", "yes")) return(TRUE)
    if (ans %in% c("n", "no"))  return(FALSE)
    cat_line("  ✗  Please enter y or n.")
  }
}


# =============================================================================
#  1.  MONTY HALL PROBLEM
# =============================================================================
simulate_monty_hall <- function() {
  banner("MONTY HALL PROBLEM  (Let's Make a Deal)")
  
  cat_line(
    "\nSetup:",
    "\n  • 3 doors – one hides a car, two hide goats.",
    "\n  • You pick a door.",
    "\n  • The host (who knows) opens a different door revealing a goat.",
    "\n  • You may SWITCH to the remaining door or STAY with your pick.",
    "\n  • Both car position AND initial door choice are randomised.\n"
  )
  
  n_games <- ask_int("How many games to simulate? (e.g. 10000): ", min = 1)
  
  # ── simulation ────────────────────────────────────────────────────────────
  set.seed(NULL)                          # fresh randomness every run
  
  car_door    <- sample(1:3, n_games, replace = TRUE)
  player_pick <- sample(1:3, n_games, replace = TRUE)
  
  # Host opens a door: not the player's pick, not the car door, goat behind it
  host_opens <- vapply(seq_len(n_games), function(i) {
    choices <- setdiff(1:3, c(car_door[i], player_pick[i]))
    if (length(choices) == 1) choices else sample(choices, 1)
  }, integer(1))
  
  # Switch door = the one that is neither player_pick nor host_opens
  switch_door <- vapply(seq_len(n_games), function(i) {
    setdiff(1:3, c(player_pick[i], host_opens[i]))
  }, integer(1))
  
  stay_wins   <- sum(player_pick == car_door)
  switch_wins <- sum(switch_door == car_door)
  
  # ── results ───────────────────────────────────────────────────────────────
  sep()
  cat_line("  RESULTS after ", format(n_games, big.mark = ","), " games\n")
  cat_line(sprintf("  %-28s %8s  (%5.1f%%)",
                   "Wins by STAYING:",
                   format(stay_wins,   big.mark = ","),
                   100 * stay_wins   / n_games))
  cat_line(sprintf("  %-28s %8s  (%5.1f%%)",
                   "Wins by SWITCHING:",
                   format(switch_wins, big.mark = ","),
                   100 * switch_wins / n_games))
  sep()
  cat_line("\n  Theoretical values:  STAY ≈ 33.3%  |  SWITCH ≈ 66.7%\n")
  
  # ── quick ASCII bar chart ─────────────────────────────────────────────────
  bar_width <- 40
  stay_bar   <- round(bar_width * stay_wins   / n_games)
  switch_bar <- round(bar_width * switch_wins / n_games)
  cat_line("  STAY   [", strrep("█", stay_bar),
           strrep("░", bar_width - stay_bar), "]")
  cat_line("  SWITCH [", strrep("█", switch_bar),
           strrep("░", bar_width - switch_bar), "]")
  cat_line()
  
  invisible(list(stay = stay_wins, switch = switch_wins, n = n_games))
}


# =============================================================================
#  2.  LOTTO SIMULATION  (6 from 49, configurable)
# =============================================================================
simulate_lotto <- function() {
  banner("LOTTO SIMULATION")
  
  cat_line(
    "\nSetup:",
    "\n  • 6 numbers drawn from 1–49 without replacement.",
    "\n  • Enter your 6 lucky numbers.",
    "\n  • Simulation checks how often you match 3, 4, 5, or 6 numbers.\n"
  )
  
  # ── user enters lucky numbers ─────────────────────────────────────────────
  lucky <- integer(0)
  cat_line("Enter your 6 lucky numbers (1–49, one per line):")
  while (length(lucky) < 6) {
    num <- ask_int(sprintf("  Number %d: ", length(lucky) + 1), min = 1, max = 49)
    if (num %in% lucky) {
      cat_line("  ✗  Already chosen – pick a different number.")
    } else {
      lucky <- c(lucky, num)
    }
  }
  cat_line("\n  Your numbers: ", paste(sort(lucky), collapse = "  "), "\n")
  
  n_games <- ask_int("How many draws to simulate? (e.g. 1000000): ", min = 1)
  
  # ── simulation ────────────────────────────────────────────────────────────
  set.seed(NULL)
  matches <- vapply(seq_len(n_games), function(i) {
    draw <- sample(1:49, 6)
    sum(lucky %in% draw)
  }, integer(1))
  
  # ── results ───────────────────────────────────────────────────────────────
  sep()
  cat_line("  RESULTS after ", format(n_games, big.mark = ","), " draws\n")
  
  prizes <- data.frame(
    Tier              = c("6 correct (Jackpot)",
                          "5 correct", "4 correct", "3 correct",
                          "2 correct", "1 correct", "0 correct"),
    Correct           = 6:0,
    Theoretical_Prob  = c(
      1 / choose(49,6),
      choose(6,5)*choose(43,1) / choose(49,6),
      choose(6,4)*choose(43,2) / choose(49,6),
      choose(6,3)*choose(43,3) / choose(49,6),
      choose(6,2)*choose(43,4) / choose(49,6),
      choose(6,1)*choose(43,5) / choose(49,6),
      choose(6,0)*choose(43,6) / choose(49,6)
    )
  )
  
  for (k in 6:0) {
    cnt   <- sum(matches == k)
    prob  <- cnt / n_games
    theor <- prizes$Theoretical_Prob[prizes$Correct == k]
    cat_line(sprintf("  %-22s  found %8s  (%9.6f%%)  theory: %.6f%%",
                     prizes$Tier[prizes$Correct == k],
                     format(cnt, big.mark = ","),
                     100 * prob,
                     100 * theor))
  }
  
  best <- max(matches)
  cat_line(sprintf("\n  Best result in %s draws: %d correct numbers!",
                   format(n_games, big.mark = ","), best))
  sep()
  cat_line()
  
  invisible(list(matches = matches, n = n_games, lucky = lucky))
}


# =============================================================================
#  3.  COLLECTOR'S PROBLEM
# =============================================================================
simulate_collectors <- function() {
  banner("COLLECTOR'S PROBLEM  (Coupon Collector)")
  
  cat_line(
    "\nSetup:",
    "\n  • There are N distinct items (e.g. stickers, cards, coupons).",
    "\n  • Each purchase gives ONE item drawn uniformly at random.",
    "\n  • How many purchases are needed to collect ALL N items?",
    "\n  • You can set a custom probability p ≤ 1 to model biased draws.\n",
    "  (p < 1 means with probability 1−p the draw 'fails' and you get",
    "\n   nothing useful – e.g. duplicates that cannot be traded)\n"
  )
  
  n_items  <- ask_int("Number of distinct items to collect (e.g. 50): ", min = 2)
  
  cat("\nBase probability of getting a NEW useful item per draw [default=1].\n")
  cat("  Enter a value 0 < p ≤ 1 (type 1 for the classic problem): ")
  p_raw <- suppressWarnings(as.numeric(readLines(con = stdin(), n = 1)))
  if (is.na(p_raw) || p_raw <= 0 || p_raw > 1) {
    cat_line("  Invalid input – using p = 1 (classic problem).")
    p_eff <- 1
  } else {
    p_eff <- p_raw
  }
  
  n_games  <- ask_int("\nHow many collection attempts to simulate? (e.g. 5000): ", min = 1)
  
  # ── theoretical expectation ───────────────────────────────────────────────
  # Classic: E[T] = N * H_N  where H_N = sum_{k=1}^{N} 1/k
  E_classic <- n_items * sum(1 / seq_len(n_items))
  # With success probability p: each individual item draw succeeds with p/n_items
  # so waiting time for k-th new item ~ Geometric(p*(N-k+1)/N)
  E_adjusted <- (1 / p_eff) * E_classic   # expected draws scaled by 1/p
  
  # ── simulation ────────────────────────────────────────────────────────────
  set.seed(NULL)
  draws_needed <- vapply(seq_len(n_games), function(i) {
    collected <- logical(n_items)
    total     <- 0L
    while (!all(collected)) {
      total <- total + 1L
      if (runif(1) <= p_eff) {            # does this draw yield anything?
        item <- sample.int(n_items, 1)
        collected[item] <- TRUE
      }
    }
    total
  }, integer(1))
  
  # ── results ───────────────────────────────────────────────────────────────
  sep()
  cat_line("  RESULTS after ",
           format(n_games, big.mark = ","), " complete collections\n")
  cat_line(sprintf("  %-35s %10.2f", "Simulated mean draws:",   mean(draws_needed)))
  cat_line(sprintf("  %-35s %10.2f", "Theoretical expectation:", E_adjusted))
  cat_line(sprintf("  %-35s %10.2f", "Simulated median:",        median(draws_needed)))
  cat_line(sprintf("  %-35s %10d",   "Min draws observed:",      min(draws_needed)))
  cat_line(sprintf("  %-35s %10d",   "Max draws observed:",      max(draws_needed)))
  cat_line(sprintf("  %-35s %10.2f", "Std deviation:",           sd(draws_needed)))
  sep()
  
  # ── histogram (ASCII) ─────────────────────────────────────────────────────
  cat_line("\n  Distribution of draws needed (ASCII histogram):\n")
  brks  <- pretty(draws_needed, n = 15)
  h     <- hist(draws_needed, breaks = brks, plot = FALSE)
  max_c <- max(h$counts)
  hw    <- 35
  for (i in seq_along(h$counts)) {
    bar_len <- round(hw * h$counts[i] / max_c)
    cat_line(sprintf("  %6.0f–%-6.0f |%s %d",
                     h$breaks[i], h$breaks[i+1],
                     strrep("█", bar_len),
                     h$counts[i]))
  }
  cat_line()
  
  invisible(list(draws = draws_needed, n = n_games,
                 n_items = n_items, p = p_eff))
}


# =============================================================================
#  MAIN MENU
# =============================================================================
main <- function() {
  repeat {
    banner("PROBABILITY SIMULATIONS")
    cat_line(
      "\n  Choose a simulation:",
      "\n",
      "\n  [1]  Monty Hall Problem  (Let's Make a Deal)",
      "\n  [2]  Lotto               (6 from 49)",
      "\n  [3]  Collector's Problem (Coupon Collector)",
      "\n  [0]  Exit",
      "\n"
    )
    choice <- ask_int("Your choice: ", min = 0, max = 3)
    
    if (choice == 0) {
      cat_line("\nGoodbye!\n")
      break
    } else if (choice == 1) {
      simulate_monty_hall()
    } else if (choice == 2) {
      simulate_lotto()
    } else if (choice == 3) {
      simulate_collectors()
    }
    
    cat_line()
    if (!ask_yn("Run another simulation?")) {
      cat_line("\nGoodbye!\n")
      break
    }
  }
}

# ── Entry point ───────────────────────────────────────────────────────────────
main()