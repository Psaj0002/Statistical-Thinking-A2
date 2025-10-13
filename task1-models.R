# Load required libraries
library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(purrr)

# Step 1: Read data
pedestrians = read.csv("./data/pedestrians.csv")

# Step 2: Convert to long format for easier analysis
pedestrians_long = pedestrians |>
  pivot_longer(
    cols = everything(),
    names_to = "Crossing",
    values_to = "Count"
  )
# Step 5: Fit Poisson models for each crossing
models = pedestrians_long |>
  group_by(Crossing) |>
  mutate(model = list(glm(Count ~ 1, family = poisson, data = cur_data())))

# Step 6: Extract model summaries safely
model_results = models |>
  distinct(Crossing, model) |>
  mutate(
    tidy_out = purrr::map(model, broom::tidy)
  ) |>
  tidyr::unnest(tidy_out) |>
  select(Crossing, term, estimate, std.error, p.value) |>
  mutate(Expected_Mean = exp(estimate))

# Step 7: Display results
kable(model_results)

