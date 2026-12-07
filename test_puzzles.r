# ==============================================================================
# R CONNECTIONS: PUZZLE JSON VALIDATION SCRIPT
# ==============================================================================
library(jsonlite)

validate_puzzles <- function(filepath = "puzzles.json") {
  cat("\n============================================================\n")
  cat("                 VALIDATING PUZZLE JSON FILE                \n")
  cat("============================================================\n")
  
  if (!file.exists(filepath)) {
    stop(sprintf("[FAIL] Error: Could not find file '%s'.", filepath))
  }
  
  # Try loading and parsing JSON
  puzzles <- tryCatch({
    jsonlite::fromJSON(filepath, simplifyVector = FALSE)
  }, error = function(e) {
    stop(sprintf("[FAIL] JSON Syntax Error: %s", e$message))
  })
  
  cat(sprintf("[PASS] Successfully loaded JSON. Found %d puzzle(s).\n", length(puzzles)))
  cat("------------------------------------------------------------\n")
  
  all_valid <- TRUE
  
  for (i in seq_along(puzzles)) {
    p <- puzzles[[i]]
    puzzle_label <- sprintf("Puzzle #%d ('%s')", ifelse(is.null(p$id), i, p$id), ifelse(is.null(p$title), "Untitled", p$title))
    
    # Check 1: Must have groups list
    if (is.null(p$groups) || length(p$groups) != 4) {
      cat(sprintf("[FAIL] %s: Must contain exactly 4 groups (found %d).\n", puzzle_label, length(p$groups)))
      all_valid <- FALSE
      next
    }
    
    # Collect all words across the 4 groups
    all_puzzle_words <- c()
    group_valid <- TRUE
    
    for (g_idx in seq_along(p$groups)) {
      grp <- p$groups[[g_idx]]
      
      if (is.null(grp$words) || length(grp$words) != 4) {
        cat(sprintf("[FAIL] %s, Group %d ('%s'): Must contain exactly 4 words.\n", 
                    puzzle_label, g_idx, grp$category %||% "Unknown"))
        group_valid <- FALSE
      } else {
        all_puzzle_words <- c(all_puzzle_words, toupper(trimws(grp$words)))
      }
    }
    
    if (!group_valid) {
      all_valid <- FALSE
      next
    }
    
    # Check 2: Must have exactly 16 unique words total
    unique_words <- unique(all_puzzle_words)
    if (length(unique_words) != 16) {
      cat(sprintf("[FAIL] %s: Contains duplicate or missing words! Expected 16 unique words, found %d unique out of %d total.\n",
                  puzzle_label, length(unique_words), length(all_puzzle_words)))
      
      # Print duplicates if any exist
      dups <- all_puzzle_words[duplicated(all_puzzle_words)]
      if (length(dups) > 0) {
        cat(sprintf("       Duplicate words detected: %s\n", paste(unique(dups), collapse = ", ")))
      }
      all_valid <- FALSE
    } else {
      cat(sprintf("[PASS] %s: Valid (4 groups, 16 unique words).\n", puzzle_label))
    }
  }
  
  cat("------------------------------------------------------------\n")
  if (all_valid) {
    cat("RESULT: ALL PUZZLES PASSED VALIDATION! Ready to play.\n")
  } else {
    cat("RESULT: VALIDATION FAILED. Please review errors above.\n")
  }
  cat("============================================================\n\n")
}

# Run the validation check when sourced or executed
validate_puzzles()