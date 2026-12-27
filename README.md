# When Is a Coach's Challenge Worth It?

A decision tool for out-of-bounds coach's challenges in men's college basketball.

![App screenshot](app_screenshot.png)

## The question
Coaches can now challenge out-of-bounds calls, but a failed challenge costs a timeout and the right to challenge again. How sure should a staff be that a call is wrong before challenging?

## Approach
- Fit four win probability models on 1M+ possessions (logistic, logistic with time interactions, lasso, GAM) and chose among them with game-grouped cross-validation
- Estimated the value of the ball at each shot-clock reading from plays around real challenges
- Combined these into a confidence threshold, p*, for each game state
- Built an R Shiny app where a video coordinator enters the game state and gets the threshold

## Files
- `00_setup.R` to `06_report_figures.R`: the pipeline, in order
- `app.R`: the Shiny app
- `NCAA Challenge Model.pdf`: full report

## Data
Play-by-play data from CBB Analytics, not included in this repo.
