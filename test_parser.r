# ==============================================================================
# UNIT TESTS FOR parse_player_input
# ==============================================================================

source("group_9.R")

# Mock board state with 8 remaining words
remaining_words <- c("HEARTS", "DIAMONDS", "CLUBS", "SPADES", "CREW", "ANKLE", "TUBE", "COMPRESSION")

# Define test cases: list of input strings and expected output types
test_cases <- list(
  list(input = "1 2 3 4",                     expected_type = "GUESS",   desc = "Valid space-separated numbers"),
  list(input = "HEARTS, DIAMONDS, CLUBS, SPADES", expected_type = "GUESS",   desc = "Valid comma-separated words"),
  list(input = "S",                           expected_type = "SHUFFLE", desc = "Shuffle shorthand command"),
  list(input = "SHUFFLE",                     expected_type = "SHUFFLE", desc = "Full shuffle command"),
  list(input = "H",                           expected_type = "HINT",    desc = "Hint shorthand command"),
  list(input = "Q",                           expected_type = "QUIT",    desc = "Quit shorthand command"),
  list(input = "1 2 3 99",                    expected_type = "ERROR",   desc = "Out of range number index"),
  list(input = "APPLE, BANANA, CHERRY, DATE", expected_type = "ERROR",   desc = "Words not currently on board"),
  list(input = "HEARTS DIAMONDS",             expected_type = "ERROR",   desc = "Too few items entered")
)

# Run the test suite
cat("\n============================================================\n")
cat("                  RUNNING PARSER UNIT TESTS                 \n")
cat("============================================================\n")

passed_count <- 0
for (i in seq_along(test_cases)) {
  tc <- test_cases[[i]]
  
  # Wrap in tryCatch to ensure errors don't crash the script runner
  result <- tryCatch({
    parse_player_input(tc$input, remaining_words)
  }, error = function(e) {
    list(type = "CRASH", msg = e$message)
  })
  
  is_match <- (result$type == tc$expected_type)
  if (is_match) passed_count <- passed_count + 1
  
  status_label <- if (is_match) "[PASS]" else "[FAIL]"
  cat(sprintf("%s Test %d: %-35s | Input: '%s'\n", status_label, i, tc$desc, tc$input))
  
  if (!is_match) {
    cat(sprintf("     -> Expected type: %s | Got type: %s\n", tc$expected_type, result$type))
  }
}

cat("------------------------------------------------------------\n")
cat(sprintf("Results: %d / %d tests passed.\n", passed_count, length(test_cases)))
cat("============================================================\n\n")