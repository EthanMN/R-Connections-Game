# Bruin Connections 🧩

> A modular, text-based word puzzle game inspired by *The New York Times* Connections, implemented entirely in **Base R** with an external JSON puzzle bank. Developed as a final project for UCLA Stats 20.

---

## 🎮 Overview

**Bruin Connections** brings the addictive grid-grouping puzzle experience straight to your terminal or R console. Players are presented with a randomized grid of 16 words and must deduce four hidden categories of four words each, navigating mistake limits, shuffle options, and strategic hints.

---

## ✨ Key Features

* **Modular JSON Architecture:** Puzzles are completely decoupled from game logic and housed in an external `puzzles.json` file, allowing seamless addition of new puzzle banks without modifying source code.
* **Flexible Input Parsing:** Supports both space-separated numeric grid indices (e.g., `1 5 9 12`) and comma-separated word lists (e.g., `HEARTS, DIAMONDS, CLUBS, SPADES`).
* **Live Game State Tracking:** Features an ASCII mistake counter (`[*] [*] [*] [*]`), real-time board updates, solved category headers with difficulty badges, and a log of previous incorrect guesses.
* **Smart Feedback Engine:** Detects "One Away!" near-misses (`3/4` correct matches) to guide player strategy.
* **Automated Unit Testing:** Includes dedicated R test scripts for verifying both user input parsing and JSON puzzle structural integrity.

---

## 📂 Project Structure

``` text
R-Connections-Game/
├── group_9.r            # Main game script & REPL loop
├── puzzles.json         # External modular puzzle data (12 puzzles)
├── test_parser.R        # Unit tests for input parsing
├── test_puzzles.R       # Automated validation script for JSON puzzle bank
└── README.md            # Project documentation
```
## 🚀 Getting Started

### Prerequisites
Make sure you have **R** installed along with the `jsonlite` package for parsing JSON files. You can install `jsonlite` from the R console by running:
`install.packages("jsonlite")`

### How to Play
1. Clone or open your repository in VS Code or RStudio.
2. Open an R terminal and source the main script:
   `source("group_9.r")`
3. Launch the game by running:
   `play_connections()`
4. Follow the interactive menu prompts to select a puzzle by ID, choose a random puzzle (`R`), or quit (`Q`).

---

## 🧪 Running Tests

* **Verify Puzzle Integrity:** To ensure your `puzzles.json` file is properly formatted and contains valid 16-word puzzles, run the automated validation test from your terminal:
  `Rscript test_puzzles.R`
* **Test Input Parsing:** To check the input parser logic across various edge cases and command shorthands:
  `Rscript test_parser.R`
