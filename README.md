# stat184-madisynbreon
#Group Member : Madisyn Breon

install.packages("tidyverse")
library(tidyverse)

usrec <- read_csv("data/raw/USREC.csv")
unrate <- read_csv("data/raw/UNRATE.csv")

head(usrec)
head(unrate)

glimpse(unrate)
glimpse(usrec)

combined_data <- unrate |>
  left_join(usrec,by = "observation_date")
glimpse(combined_data)

colSums(is.na(combined_data))
summary(combined_data)

combined_data |>
  filter(is.na(UNRATE))
cleaned_data <- combined_data |>
  filter(!is.na(UNRATE))
nrow(cleaned_data)

cleaned_data <- cleaned_data |>
  mutate(
    recession_status = if_else(
      USREC == 1,
      "Recession",
      "No Recession"
    )
  )

glimpse(cleaned_data)

count(cleaned_data, recession_status)

summary_stats <- cleaned_data |>
  group_by(recession_status) |>
  summarise(
    observations = n(),
    mean_unemployment = mean(UNRATE),
    median_unemployment = median(UNRATE),
    sd_unemployment = sd(UNRATE)
  )

summary_stats

as.data.frame(summary_stats)

#Average unemployment rate
get_average <- function(data) {
  mean(data$UNRATE)
}

#Average unemployment rate during recessions
recession_average <- get_average(
  filter(cleaned_data, USREC == 1)
)

recession_average


#Average unemployment rate outside recessions
non_recession_average <- get_average(
  filter(cleaned_data, USREC == 0)
)

non_recession_average


ggplot(cleaned_data, aes(x = UNRATE)) +
  geom_histogram(
    binwidth = 0.5,
    fill = "lightblue",
    color = "white"
  ) +
  labs (
    title = "Distribution of U.S. Unemployment Rates",
    x = "Unemployment Rate (%)",
    y = "Number of Months"
  ) +
  theme_minimal()
  
ggplot(cleaned_data,
  aes(x = recession_status, y = UNRATE,
    fill = recession_status)) +
    geom_boxplot() +
    scale_fill_manual(
      values = c(
      "No Recession" = "deeppink4",
      "Recession" = "darkcyan"
      )
    ) +
    labs(
      title = "Unemployment Rates During Recessions vs. Expansions",
      x = "Economic Condition",
      y = "Unemployment Rate (%)"
    ) +
    theme_minimal() +
    theme(legend.position = "none")


mean_difference <- recession_average - 
  non_recession_average

ggplot(summary_stats,
  aes(x = recession_status, 
      y = mean_unemployment,
      fill = recession_status)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(
      round(mean_unemployment, 2), "%"
    )),
    vjust = -0.5,
    size = 5
  ) +
  scale_fill_manual(
    values = c(
      "No Recession" = "deeppink4",
      "Recession" = "darkcyan"
    )
  ) +
  annotate(
    "text",
    x = 1.5, 
    y = 7.1, 
    label = paste(
    "Difference:",
    round(mean_difference, 2),
    "percentage points"
    ),
    size = 4
  ) +
  labs(
    title = "Unemployment Is Higher During Recessions",
    x = "Economic Condition",
    y = "Average Unemployment Rate (%)"
  ) + 
  coord_cartesian(ylim = c(0,7.5)) +
  theme_minimal() +
  theme(legend.position = "none")


unemployment_test <- t.test(
  UNRATE ~ recession_status,
  data = cleaned_data
)

unemployment_test

test_p_value <- unemployment_test$p.value
test_confidence_interval <-
  unemployment_test$conf.int
test_statistic <- unemployment_test$statistic
test_degree_freedom <- unemployment_test$parameter



