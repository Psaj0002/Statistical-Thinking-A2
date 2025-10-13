# Load ggplot2
library(ggplot2)

# Convert data to long format
ped_long <- tidyr::pivot_longer(ped,
                                cols = everything(),
                                names_to = "crossing",
                                values_to = "count")

pois_mod <- glm(count ~ crossing, data = ped_long, family = poisson())

summary(pois_mod)
# Create a simple boxplot
ggplot(ped_long, aes(x = crossing, y = count)) +
  geom_boxplot(fill = "skyblue", color = "black") +
  labs(title = "Pedestrian Counts by Crossing",
       x = "Crossing Location",
       y = "Number of Pedestrians") +
  theme_minimal()

ggsave("boxplot_pedestrian_counts.png", width = 8, height = 6, dpi = 300)

ggplot(ped_long, aes(x = count, colour = crossing, fill = crossing)) +
  geom_density(alpha = 0.3) +
  labs(title = "Density Plot of Pedestrian Counts",
       x = "Number of Pedestrians", y = "Density") +
  theme_minimal()
