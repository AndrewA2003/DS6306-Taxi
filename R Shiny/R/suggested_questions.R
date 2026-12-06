#####################################################################
# R Shiny / R/suggested_questions.R
# The clickable example questions on the "Ask the analysis" page.
#####################################################################
# Grouped to cover each kind of question the assignment lists: summaries,
# tipping patterns, differences across times / trip conditions, and model results.
suggested <- list(
  "Summaries" = c("Summarize the key findings of the project",
                  "What percent of the fare does the average rider tip?"),
  "Times & trip conditions" = c("Do riders tip more on weekdays or weekends?",
                                "Does tipping change by time of day?",
                                "Does tipping change by month?",
                                "Why do negotiated fares get lower tips?",
                                "Why do short trips have a higher tip percentage?"),
  "The model" = c("How accurate is the model?",
                  "How much does each extra dollar of fare add to the tip?",
                  "Were any outliers removed?"),
  "The data" = c("Why were cash trips excluded?",
                 "What time window and year does the project study?")
)

