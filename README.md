
# FIFA World Cup Qatar 2022

An R Shiny app for comparing two teams from the 2022 Men's World Cup in Qatar. Pick a team and one of the opponents they faced, and the app shows how the two teams did against each other.

**[Live Shiny App](https://aliannxu.shinyapps.io/fifa-world-cup/)**



## What the app shows

| Tab | Chart | What it compares |
|---|---|---|
| Possession | Pie chart | Percent of the match each team had the ball |
| Goals | Bar chart | Goals scored by each team |
| Assists | Bar chart | Assists by each team |
| Goal Preventions | Bar chart | Goal preventions by each team |

## How to use it

1. Move the slider to choose a group (A to H).
2. Choose a team from that group.
3. Choose an opponent. The list only includes teams they played, in the group stage or the knockout rounds.
4. Click through the tabs to see each statistic.



## Important Notes

- **Possession does not add up to 100%.** The data has a separate "in contest" share for when neither team controlled the ball. The pie chart leaves it out.
- **Goals do not include penalty shootouts.** For example, the final shows as 3–3.
- **Croatia and Morocco played twice.** For this pair, the app averages possession and adds up the other statistics across both matches.

## Built with

- **R** and **Shiny**  
- **shinyWidgets**  
- **dplyr**, **stringr**, **readr**  
- **ggplot2** 

## Conclusion

Made by AliAnn Xu as the final project for STAT 6365E: Modern Statistical Programming at the University of Georgia.
