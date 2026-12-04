library(pacman)
p_load(readr, dplyr, ggplot2, tidyverse)


# ── 1. Load raw data ──────────────────────────────────────────────────────────
wordle_raw <- read_csv("wordle_games.csv", show_col_types = FALSE) |> 
  select(Game, Trial, Username, target)  |> 
  mutate(solved = Trial <= 6)

# Word lists used to build word features
valid_solutions <- read_csv("valid_solutions.csv", show_col_types = FALSE)
valid_guesses   <- read_csv("valid_guesses.csv",   show_col_types = FALSE)


# ── 2. Filter to frequent players ─────────────────────────────────────────────
repeat_users <- wordle_raw  |> 
  group_by(Username)  |> 
  summarise(n_games = n_distinct(Game))  |> 
  filter(n_games > 10)

wordle_games <- wordle_raw  |> 
  semi_join(repeat_users, by = "Username")


# ── 3. Aggregate to puzzle level ───────────────────────────────────────────────
puzzles <- wordle_games  |> 
  group_by(Game, target)  |> 
  summarise(
    n_users             = n(),
    fail_rate           = mean(!solved),
    mean_guesses_solved = mean(Trial[solved]),
    .groups = "drop"
  )


# ── 4. Build word-feature helpers ─────────────────────────────────────────────
solutions <- tolower(valid_solutions$word)   # 2,315 possible answers
guesses   <- tolower(valid_guesses$word)     # 10,657 valid guesses
all_words <- union(solutions, guesses)       # 12,972 total valid words

letter_freq <- solutions  |> 
  strsplit("")  |> 
  unlist()  |> 
  table()  |> 
  prop.table()

count_neighbors <- function(word, wordlist) {
  m <- do.call(rbind, strsplit(wordlist, ""))
  w <- strsplit(word, "")[[1]]
  sum(rowSums(m != rep(w, each = nrow(m))) == 1)
}

# ── 5. Add word features to puzzle table ──────────────────────────────────────
puzzles <- puzzles  |> 
  mutate(
    word          = tolower(target),
    has_repeat    = map_lgl(word, ~ anyDuplicated(strsplit(.x, "")[[1]]) > 0),
    letter_score  = map_dbl(word, ~ unname(mean(letter_freq[strsplit(.x, "")[[1]]]))),
    neighbors_sol = map_int(word, count_neighbors, wordlist = solutions)
  )


# ── 6. Add word frequency (OpenSubtitles) ─────────────────────────────────────
freq <- read_delim("en_full.txt", delim = " ",
                   col_names = c("word", "count"),
                   quote = "", show_col_types = FALSE)  |> 
  mutate(word = tolower(word))  |> 
  group_by(word)  |> 
  summarise(count = sum(count), .groups = "drop")

total_tokens <- sum(freq$count)

puzzles <- puzzles  |> 
  left_join(freq, by = "word")  |> 
  mutate(log_freq = log10(count / total_tokens * 1e6))

puzzles  |> 
  summarise(n_missing_freq = sum(is.na(log_freq)))

# ── 6b. Rhyme-trap measure: largest one-letter group ──────────────────────────
max_slot_neighbors <- function(word, wordlist) {
  m <- do.call(rbind, strsplit(wordlist, ""))
  w <- strsplit(word, "")[[1]]
  max(sapply(1:5, function(i) {
    same_other4 <- rowSums(m[, -i] == matrix(w[-i], nrow(m), 4, byrow = TRUE)) == 4
    sum(same_other4 & m[, i] != w[i])
  }))
}

familiar_guesses <- freq  |> 
  filter(word %in% guesses, count / total_tokens * 1e6 >= 1)  |> 
  pull(word)
familiar_words <- union(solutions, familiar_guesses)

puzzles <- puzzles  |> 
  mutate(
    max_slot     = map_int(word, max_slot_neighbors, wordlist = familiar_words),
    max_slot_sol = map_int(word, max_slot_neighbors, wordlist = solutions),
    max_slot_all = map_int(word, max_slot_neighbors, wordlist = all_words)
  )


# ── 7. Derived modeling variables ─────────────────────────────────────────────
puzzles <- puzzles  |> 
  mutate(
    n_fail         = round(fail_rate * n_users),
    letter_score_z = as.numeric(scale(letter_score))
  )


# ── 8. Save analysis-ready table ──────────────────────────────────────────────
write_csv(puzzles, "puzzles.csv")


