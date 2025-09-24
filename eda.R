library(tidyverse)
library(scales)

options(scipen = 999)

source("load_data.R")

data |> ggplot(aes(x = Spend / 1e6, y = Revenue / 1e6, size=Market_Share, color = Sport)) +
  scale_color_manual(values = setNames(data$Color, data$Sport)) +
  scale_size_continuous(labels = percent_format()) +
  geom_point() + 
  geom_smooth(method = "lm", se = TRUE, color = "gray", alpha=.2, show.legend=FALSE) +
  labs(title = "Revenue By Spend",
       x = "Marketing Spend $M",
       y = "Revenue $M",
       size = "Market Share") + 
  theme_minimal()


data |> ggplot(aes(x = Spend / 1e6, y = Market_Share, size=Revenue, color = Sport)) +
  scale_color_manual(values = setNames(data$Color, data$Sport)) +
  scale_y_continuous(labels = percent_format()) + 
  geom_point() + 
  geom_smooth(method = "lm", se = TRUE, color = "gray", alpha=.2, show.legend=FALSE) +
  labs(title = "Market Share By Spend",
       x = "Marketing Spend $M",
       y = "Market Share",
       size = "Revenue $M") + 
  theme_minimal()

data |> ggplot(aes(x = Competitor_ROI, ROI, size = Market_Size/1e6, color = Sport)) + 
  scale_color_manual(values = setNames(data$Color, data$Sport)) +
  geom_point() + 
  labs(title = "ROI Comparison",
       x = "Competitors ROI",
       y = "ASC ROI",
       size = "Market Size (M)") + 
  theme_minimal()


