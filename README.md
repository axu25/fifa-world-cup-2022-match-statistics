Final project for STAT 6365E: Modern Statistical Programming at the University of Georgia. 
# FIFA World Cup 2022 Match Statistics

An R Shiny app for comparing two teams from the 2022 Men's World Cup in Qatar. Pick a team and one of the opponents they faced, and the app shows how the two teams did against each other.

**[Try the live app](https://aliannxu.shinyapps.io/fifa-world-cup/)**

![Goals tab showing Argentina with 2 goals and Australia with 1](goals-tab.jpg)

## Why I made this

A final score only tells part of the story. I wanted an easy way to look at two teams side by side and see who had the ball more, who set up goals, and who stopped them.

## What the app shows

| Tab | Chart | What it compares |
|---|---|---|
| Possession | Pie chart | Percent of the match each team had the ball |
| Goals | Bar chart | Goals scored by each team |
| Assists | Bar chart | Assists by each team |
| Goal Preventions | Bar chart | Goal preventions by each team |

![Possession tab showing Argentina at 53% and Australia at 35%](possession-tab.jpg)

## How to use it

1. Move the slider to choose a group (A to H).
2. Choose a team from that group.
3. Choose an opponent. The list only includes teams they played, in the group stage or the knockout rounds.
4. Click through the tabs to see each statistic.

## Run it on your computer

Install the packages in R:

```r
install.packages(c("shiny", "shinyWidgets", "readr", "stringr", "dplyr", "ggplot2"))
```

Then run the app straight from GitHub:

```r
shiny::runGitHub("fifa-world-cup-2022-match-statistics", "axu25", ref = "main")
```

Or download the repository, open `app.R` in RStudio, and click **Run App**. Keep `app.R` and the CSV file in the same folder.

## Data

`fifa_world_cup_matches.csv` has one row for each of the 64 matches and 88 columns, covering all 32 teams. The app uses only some of the columns. The rest include passes, shots, fouls, and corners.

<!-- Add the data source here, for example: Source: [dataset name](link) -->

Before plotting, the app:

- changes team names from all capitals to title case
- renames "Korea Republic" to "South Korea"
- pulls the group letter from the match category
- turns possession values such as "42%" into numbers

## Good to know

- **Possession does not add up to 100%.** The data has a separate "in contest" share for when neither team controlled the ball. The pie chart leaves it out.
- **Goals do not include penalty shootouts.** For example, the final shows as 3–3.
- **Croatia and Morocco played twice.** For this pair, the app averages possession and adds up the other statistics across both matches.

## Built with

- **R** and **Shiny** for the app
- **shinyWidgets** for the group slider
- **dplyr**, **stringr**, and **readr** for loading and cleaning the data
- **ggplot2** for the charts

## Files

| File | Description |
|---|---|
| `app.R` | Data cleaning, user interface, and server code |
| `fifa_world_cup_matches.csv` | Match data |
| `goals-tab.jpg`, `possession-tab.jpg` | Screenshots used in this README |

## About

Made by AliAnn Xu as the final project for STAT 6365E: Modern Statistical Programming at the University of Georgia.
