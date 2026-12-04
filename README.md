# Streak Killers: What Makes a Wordle Answer Hard?

## Data sources
1. **Wordle results shared on Twitter** (Kaggle): one row per tweet, covering
   games 196–515.
   <[https://www.kaggle.com/datasets/scarcalvetsis/wordle-games](https://www.kaggle.com/datasets/scarcalvetsis/wordle-games)>
3. **Wordle word lists**: `valid_solutionwers` and
   `valid_guesses.csv`
   <[URL](https://www.kaggle.com/datasets/bcruise/wordle-valid-words)>
5. **Word frequency**: OpenSubtitles 2018txt`, from
   HermitDave/FrequencyWords (https://github.com/hermitdave/FrequencyWords),
   CC BY-SA 4.0.

## How to reproduce
Put all data files in the project folder, then run these in order from that folder:

1. `blog.R`: keeps players who appear in more than 10 games, collapses the
   data to one row per puzzle (fail rate vers), adds
   word features, and writes `puzzles.csv`.
2. `models.R`: fits weighted OLS models with
   HC1 robust standard errors.

**R packages:** tidyverse, scales, patchwork, stargazer, sandwich, lmtest,
knitr, pacman
