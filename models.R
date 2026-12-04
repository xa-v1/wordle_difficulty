library(pacman)
p_load(tidyverse, scales, patchwork, stargazer, sandwich, lmtest)

puzzles <- read_csv("puzzles.csv", show_col_types = FALSE) %>%
  mutate(fail_pct = 100 * fail_rate)

p_fail <- ggplot(puzzles, aes(Game, fail_rate)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  scale_y_continuous(labels = percent) +
  labs(title = "Fail Rate Over Time", x = NULL, y = "Fail rate") +
  theme_minimal()

p_guess <- ggplot(puzzles, aes(Game, mean_guesses_solved)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Average Guesses Over Time", x = "Puzzle number",
       y = "Mean guesses (solvers only)") +
  theme_minimal()

p_fail / p_guess

m_fail  <- lm(fail_pct ~ Game + log_freq + letter_score_z + max_slot + has_repeat,
              weights = n_users, data = puzzles)
m_guess <- lm(mean_guesses_solved ~ Game + log_freq + letter_score_z + max_slot + has_repeat,
              weights = n_users, data = puzzles)

rob <- function(m) coeftest(m, vcov = vcovHC(m, type = "HC1"))

stargazer(m_fail, m_guess,
          type = "text", no.space = TRUE,
          title = "OLS Regressions of Puzzle Difficulty on Word Features",
          dep.var.labels = c("Fail Rate (pct. points)", "Mean Guesses"),
          dep.var.caption = "",
          covariate.labels = c("Puzzle Number", "Word Frequency",
                               "Standardized Letter Score", "Neighbors",
                               "Repeated Letter", "Constant"),
          se = list(rob(m_fail)[, 2], rob(m_guess)[, 2]),
          p  = list(rob(m_fail)[, 4], rob(m_guess)[, 4]),
          omit.stat = c("f", "ser"),
          star.cutoffs = c(0.1, 0.05, 0.01),
          notes = c("HC1 Standard Errors"),
          notes.append = TRUE, notes.align = "l")

features <- c("max_slot", "has_repeatTRUE", "letter_score_z", "log_freq")
median_fail <- median(puzzles$fail_pct)
sd_guess    <- sd(puzzles$mean_guesses_solved)

tibble(
  Feature = c("+1 Word in Largest Group", "Repeated Letter",
              "+1 SD Letter Score", "10x More Common Word"),
  `Fail Rate (pts)` = sprintf("%.2f", coef(m_fail)[features]),
  `% of Median`     = sprintf("%.0f", 100 * coef(m_fail)[features] / median_fail),
  Guesses           = sprintf("%.3f", coef(m_guess)[features]),
  `SDs of Guesses`  = sprintf("%.2f", coef(m_guess)[features] / sd_guess)
) %>%
  as.data.frame() %>%
  stargazer(type = "text", no.space = TRUE, summary = FALSE, rownames = FALSE,
            title = "Coefficients Relative to a Typical Puzzle",
            notes = c(sprintf("Median Fail Rate = %.1f percent;", median_fail),
                      sprintf("Standard Deviation of Mean Guesses = %.3f.", sd_guess)),
            notes.align = "l")

solutions <- tolower(read_csv("valid_solutions.csv", show_col_types = FALSE)$word)
guesses   <- tolower(read_csv("valid_guesses.csv", show_col_types = FALSE)$word)

letter_freq <- prop.table(table(unlist(strsplit(solutions, ""))))

freq <- read_delim("en_full.txt", delim = " ", col_names = c("word", "count"),
                   quote = "", show_col_types = FALSE) %>%
  mutate(word = tolower(word)) %>%
  group_by(word) %>%
  summarise(count = sum(count), .groups = "drop")
total_tokens <- sum(freq$count)

familiar_words <- union(
  solutions,
  freq %>% filter(word %in% guesses, count / total_tokens * 1e6 >= 1) %>% pull(word)
)

familiar_mat <- do.call(rbind, strsplit(familiar_words, ""))
max_slot_neighbors <- function(word) {
  w <- strsplit(word, "")[[1]]
  max(sapply(1:5, function(i) {
    same_other4 <- rowSums(familiar_mat[, -i] == matrix(w[-i], nrow(familiar_mat), 4, byrow = TRUE)) == 4
    sum(same_other4 & familiar_mat[, i] != w[i])
  }))
}

all_words <- tibble(word = solutions) %>%
  mutate(
    has_repeat   = map_lgl(word, ~ anyDuplicated(strsplit(.x, "")[[1]]) > 0),
    letter_score = map_dbl(word, ~ mean(letter_freq[strsplit(.x, "")[[1]]])),
    max_slot     = map_int(word, max_slot_neighbors)
  ) %>%
  left_join(freq, by = "word") %>%
  mutate(
    log_freq       = log10(count / total_tokens * 1e6),
    letter_score_z = (letter_score - mean(puzzles$letter_score)) / sd(puzzles$letter_score),
    Game           = median(puzzles$Game)
  ) %>%
  filter(!is.na(log_freq))

all_words <- all_words %>%
  mutate(
    pred_fail  = predict(m_fail,  newdata = all_words),
    pred_guess = predict(m_guess, newdata = all_words),
    difficulty = (as.numeric(scale(pred_fail)) + as.numeric(scale(pred_guess))) / 2
  ) %>%
  arrange(desc(difficulty))

all_words %>%
  slice(1:10) %>%
  transmute(
    Word            = toupper(word),
    `% Fail Rate`   = sprintf("%.1f", pred_fail),
    `Mean Guesses`  = sprintf("%.2f", pred_guess),
    Repeat          = ifelse(has_repeat, "Yes", "No"),
    `Largest Group` = max_slot,
    `Letters (SD)`  = sprintf("%.2f", letter_score_z),
    `Log Freq.`     = sprintf("%.2f", log_freq)
  ) %>%
  as.data.frame() %>%
  stargazer(type = "text", no.space = TRUE, summary = FALSE, rownames = FALSE,
            title = "The Ten Hardest Possible Answers, as Predicted by the Models",
            notes = c("Ranked by the average of the standardized predicted fail rate and guesses."),
            notes.align = "l")
