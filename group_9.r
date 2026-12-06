# ==============================================================================
# STATS 20 FINAL PROJECT: R CONNECTIONS (TEXT-BASED EDITION)
# How to play:
#   1. Source this file (or run source("connections_game.R"))
#   2. Run: play_connections()
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. PUZZLE BANK (Modular Data Layer)
# ------------------------------------------------------------------------------
get_puzzle_bank <- function() {
  list(
    list(
      id = 1,
      title = "UCLA & Campus Life",
      groups = list(
        list(
          category = "UCLA DINING HALLS",
          difficulty = "Yellow (Straightforward)",
          words = c("DE NEVE", "BRUIN PLATE", "EPICURIA", "FEAST")
        ),
        list(
          category = "THINGS FOUND ON BRUIN WALK",
          difficulty = "Green (Medium)",
          words = c("FLYERS", "SCOOTERS", "CLUB TABLES", "BEAR STATUE")
        ),
        list(
          category = "WORDS BEFORE 'HALL' ON CAMPUS",
          difficulty = "Blue (Tricky)",
          words = c("ROYCE", "POWELL", "BOELTER", "HAINES")
        ),
        list(
          category = "R FUNCTIONS HIDING IN CAMPUS WORDS",
          difficulty = "Purple (Wordplay)",
          words = c("APPLY", "MERGE", "SAMPLE", "TABLE")
        )
      )
    ),
    list(
      id = 2,
      title = "Stats 20 & Data Science",
      groups = list(
        list(
          category = "ATOMIC VECTOR TYPES IN R",
          difficulty = "Yellow (Straightforward)",
          words = c("LOGICAL", "INTEGER", "DOUBLE", "CHARACTER")
        ),
        list(
          category = "FLOW CONTROL KEYWORDS",
          difficulty = "Green (Medium)",
          words = c("WHILE", "REPEAT", "BREAK", "NEXT")
        ),
        list(
          category = "BASE R SUMMARY FUNCTIONS",
          difficulty = "Blue (Tricky)",
          words = c("MEAN", "MEDIAN", "RANGE", "QUANTILE")
        ),
        list(
          category = "THINGS THAT CAN BE 'TIDY' OR 'DIRTY'",
          difficulty = "Purple (Wordplay)",
          words = c("DATA", "ROOM", "LAUNDRY", "MARTINI")
        )
      )
    ),
    list(
      id = 3,
      title = "Wordplay & Pop Culture",
      groups = list(
        list(
          category = "CARD GAMES",
          difficulty = "Yellow (Straightforward)",
          words = c("POKER", "BRIDGE", "HEARTS", "SPADES")
        ),
        list(
          category = "THINGS WITH KEYS",
          difficulty = "Green (Medium)",
          words = c("PIANO", "KEYBOARD", "FLORIDA", "MAP")
        ),
        list(
          category = "___ CHIP",
          difficulty = "Blue (Tricky)",
          words = c("POTATO", "CHOCOLATE", "MICRO", "POKER FACE")
        ),
        list(
          category = "PALINDROMES",
          difficulty = "Purple (Wordplay)",
          words = c("RADAR", "LEVEL", "KAYAK", "CIVIC")
        )
      )
    )
  )
}

# ------------------------------------------------------------------------------
# 2. DISPLAY & FORMATTING HELPERS
# ------------------------------------------------------------------------------
print_banner <- function() {
  cat("\n============================================================\n")
  cat("                 R CONNECTIONS: WORD PUZZLE                 \n")
  cat("============================================================\n")
  cat("Goal: Group 16 words into 4 hidden categories of 4 words.\n")
  cat("Commands during play:\n")
  cat("  * Enter 4 numbers (e.g., 1 5 9 12) OR 4 exact words\n")
  cat("  * Type 'S' to shuffle the board\n")
  cat("  * Type 'H' for a hint (costs 1 life)\n")
  cat("  * Type 'Q' to quit\n")
  cat("============================================================\n\n")
}

render_board <- function(remaining_words, solved_groups, mistakes_left, past_guesses) {
  cat("\n------------------------------------------------------------\n")
  # Display Mistakes Remaining using ifelse()
  hearts <- ifelse(mistakes_left > 0,
                   paste(rep("[*]", mistakes_left), collapse = " "),
                   "NONE")
  cat("Mistakes Remaining:", hearts, "(", mistakes_left, "/ 4 )\n")
  cat("------------------------------------------------------------\n")
  
  # Show solved categories at the top using a for loop
  if (length(solved_groups) > 0) {
    cat("SOLVED CATEGORIES:\n")
    for (i in seq_along(solved_groups)) {
      grp <- solved_groups[[i]]
      cat(sprintf("  [✓] %s (%s)\n      -> %s\n",
                  grp$category,
                  grp$difficulty,
                  paste(grp$words, collapse = ", ")))
    }
    cat("------------------------------------------------------------\n")
  }
  
  # Render remaining words in a 4-column numbered grid
  n <- length(remaining_words)
  if (n > 0) {
    cat("REMAINING WORDS:\n")
    for (i in seq_len(n)) {
      cell <- sprintf("[%2d] %-14s", i, remaining_words[i])
      cat(cell)
      if (i %% 4 == 0 || i == n) {
        cat("\n")
      }
    }
    cat("------------------------------------------------------------\n")
  }
  
  # Show prior incorrect guesses so players don't repeat mistakes
  if (length(past_guesses) > 0) {
    cat("Previous Incorrect Guesses:\n")
    for (g in past_guesses) {
      cat("  - ", g, "\n", sep = "")
    }
    cat("------------------------------------------------------------\n")
  }
}

# ------------------------------------------------------------------------------
# 3. INPUT PARSING & VALIDATION
# ------------------------------------------------------------------------------
parse_player_input <- function(raw_input, remaining_words) {
  cleaned <- trimws(toupper(raw_input))
  
  # Check single-letter commands
  if (cleaned %in% c("S", "SHUFFLE")) {
    return(list(type = "SHUFFLE"))
  }
  if (cleaned %in% c("H", "HINT")) {
    return(list(type = "HINT"))
  }
  if (cleaned %in% c("Q", "QUIT", "EXIT")) {
    return(list(type = "QUIT"))
  }
  
  # Split input by commas or whitespace
  tokens <- unlist(strsplit(cleaned, "[,\\s]+"))
  tokens <- tokens[tokens != ""]
  
  # Case A: Player entered 4 numbers corresponding to grid indices
  if (length(tokens) == 4 && all(grepl("^[0-9]+$", tokens))) {
    idx <- as.integer(tokens)
    if (any(is.na(idx)) || any(idx < 1) || any(idx > length(remaining_words))) {
      return(list(type = "ERROR", msg = "Number out of range. Pick numbers shown on the board."))
    }
    if (length(unique(idx)) != 4) {
      return(list(type = "ERROR", msg = "Duplicate numbers detected. Please pick 4 distinct words."))
    }
    return(list(type = "GUESS", words = remaining_words[idx]))
  }
  
  # Case B: Player typed actual words (supports multi-word entries via comma separation)
  comma_tokens <- trimws(unlist(strsplit(cleaned, ",")))
  comma_tokens <- comma_tokens[comma_tokens != ""]
  
  candidate_words <- if (length(comma_tokens) == 4) comma_tokens else tokens
  
  if (length(candidate_words) != 4) {
    return(list(
      type = "ERROR",
      msg = "Please enter exactly 4 numbers (e.g. '1 2 3 4') or 4 comma-separated words."
    ))
  }
  
  if (length(unique(candidate_words)) != 4) {
    return(list(type = "ERROR", msg = "You entered duplicate words. Select 4 unique words."))
  }
  
  if (!all(candidate_words %in% remaining_words)) {
    bad <- candidate_words[!(candidate_words %in% remaining_words)]
    return(list(
      type = "ERROR",
      msg = paste("Invalid or already-solved word(s):", paste(bad, collapse = ", "))
    ))
  }
  
  return(list(type = "GUESS", words = candidate_words))
}

# ------------------------------------------------------------------------------
# 4. CORE GAME EVALUATION LOGIC
# ------------------------------------------------------------------------------
evaluate_guess <- function(guess_words, unsolved_groups) {
  best_overlap <- 0
  matched_group_idx <- NA
  
  for (i in seq_along(unsolved_groups)) {
    overlap <- sum(guess_words %in% unsolved_groups[[i]]$words)
    if (overlap > best_overlap) {
      best_overlap <- overlap
    }
    if (overlap == 4) {
      matched_group_idx <- i
      break
    }
  }
  
  status <- ifelse(best_overlap == 4, "MATCH",
            ifelse(best_overlap == 3, "ONE_AWAY", "MISS"))
  
  list(
    status = status,
    group_idx = matched_group_idx
  )
}

give_hint <- function(unsolved_groups) {
  # Pick the easiest remaining group (first in list) and reveal its category name
  target <- unsolved_groups[[1]]
  sample_word <- sample(target$words, 1)
  cat(sprintf("\n[HINT] Look for the category '%s' — one word in it is '%s'.\n",
              target$category, sample_word))
}

# ------------------------------------------------------------------------------
# 5. SINGLE PUZZLE SESSION LOOP
# ------------------------------------------------------------------------------
run_puzzle_session <- function(puzzle) {
  unsolved_groups <- puzzle$groups
  solved_groups <- list()
  
  # Collect all 16 words and shuffle them
  all_words <- unlist(lapply(unsolved_groups, function(g) g$words))
  remaining_words <- sample(all_words)
  
  mistakes_left <- 4
  past_guesses <- character(0)
  
  cat(sprintf("\n>>> Starting Puzzle #%d: %s <<<\n", puzzle$id, puzzle$title))
  
  # Main game loop using while()
  while (length(unsolved_groups) > 0 && mistakes_left > 0) {
    render_board(remaining_words, solved_groups, mistakes_left, past_guesses)
    
    raw_input <- readline(prompt = "Your move (4 numbers/words, S=Shuffle, H=Hint, Q=Quit): ")
    parsed <- parse_player_input(raw_input, remaining_words)
    
    if (parsed$type == "ERROR") {
      cat("\n[!] ", parsed$msg, "\n", sep = "")
      next
    }
    
    if (parsed$type == "SHUFFLE") {
      remaining_words <- sample(remaining_words)
      cat("\n[~] Board shuffled!\n")
      next
    }
    
    if (parsed$type == "HINT") {
      if (mistakes_left <= 1) {
        cat("\n[!] Not enough mistakes remaining to trade for a hint (requires > 1 life)!\n")
      } else {
        mistakes_left <- mistakes_left - 1
        give_hint(unsolved_groups)
      }
      next
    }
    
    if (parsed$type == "QUIT") {
      cat("\nExiting current puzzle...\n")
      return("QUIT")
    }
    
    # Evaluate valid 4-word guess
    guess_sorted <- sort(parsed$words)
    guess_signature <- paste(guess_sorted, collapse = ", ")
    
    if (guess_signature %in% past_guesses) {
      cat("\n[!] You already guessed that exact combination! Try something else.\n")
      next
    }
    
    result <- evaluate_guess(parsed$words, unsolved_groups)
    
    if (result$status == "MATCH") {
      matched <- unsolved_groups[[result$group_idx]]
      cat(sprintf("\n[★] CORRECT! Category: %s (%s)\n",
                  matched$category, matched$difficulty))
      
      # Move group from unsolved to solved and remove words from board
      solved_groups <- c(solved_groups, list(matched))
      unsolved_groups[[result$group_idx]] <- NULL
      remaining_words <- remaining_words[!(remaining_words %in% matched$words)]
      
    } else {
      mistakes_left <- mistakes_left - 1
      past_guesses <- c(past_guesses, guess_signature)
      
      feedback <- ifelse(result$status == "ONE_AWAY",
                         "[!] ONE AWAY! 3 of those 4 words belong together.",
                         "[X] Not quite! Those 4 words don't form a group.")
      cat("\n", feedback, "\n", sep = "")
    }
  }
  
  # End-of-game summary
  cat("\n============================================================\n")
  if (length(unsolved_groups) == 0) {
    cat("                  CONGRATULATIONS! YOU WON!                 \n")
    cat(sprintf("          Solved with %d mistake(s) remaining.\n", mistakes_left))
  } else {
    cat("                  GAME OVER — OUT OF LIVES                  \n")
    cat("Here were the remaining categories:\n")
    for (grp in unsolved_groups) {
      cat(sprintf("  * %s: %s\n", grp$category, paste(grp$words, collapse = ", ")))
    }
  }
  cat("============================================================\n")
  
  return(ifelse(length(unsolved_groups) == 0, "WIN", "LOSS"))
}

# ------------------------------------------------------------------------------
# 6. MAIN ENTRY POINT (Single-Line Launcher)
# ------------------------------------------------------------------------------
play_connections <- function() {
  print_banner()
  puzzles <- get_puzzle_bank()
  
  keep_playing <- TRUE
  while (keep_playing) {
    cat("Available Puzzles:\n")
    for (p in puzzles) {
      cat(sprintf("  [%d] %s\n", p$id, p$title))
    }
    cat("  [R] Random Puzzle\n")
    cat("  [Q] Quit\n")
    
    choice <- trimws(toupper(readline(prompt = "Select a puzzle number (or R/Q): ")))
    
    if (choice %in% c("Q", "QUIT")) {
      cat("Thanks for playing R Connections!\n")
      break
    }
    
    selected_puzzle <- NULL
    if (choice == "R") {
      selected_puzzle <- puzzles[[sample(seq_along(puzzles), 1)]]
    } else if (grepl("^[0-9]+$", choice)) {
      idx <- as.integer(choice)
      if (!is.na(idx) && idx >= 1 && idx <= length(puzzles)) {
        selected_puzzle <- puzzles[[idx]]
      }
    }
    
    if (is.null(selected_puzzle)) {
      cat("\n[!] Invalid menu selection. Please try again.\n\n")
      next
    }
    
    outcome <- run_puzzle_session(selected_puzzle)
    if (outcome == "QUIT") {
      break
    }
    
    again <- trimws(toupper(readline(prompt = "\nPlay another puzzle? (Y/N): ")))
    keep_playing <- ifelse(again %in% c("Y", "YES"), TRUE, FALSE)
  }
  
  invisible(NULL)
}