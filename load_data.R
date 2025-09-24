library(tidyverse)

data <- tibble(
  Sport = c("Golf", "Basketball", "Football","Tennis","Badminton","Table Tennis"),
  Revenue = c(15e6,9e6,8e6,4e6,1.6e6,1.3e6),
  Spend = c(8e6,3e6,5e6,2e6,2e6,1e6),
  Competitor_Spend = c(4e6,5e6,5e6,2e6,5e6,4e6),
  Market_Share = c(.8,.25,.4,.3,.12,.18),
  Industry_Growth = c(.05,.1,.4,.15,.8,.04),
  Color = c("#4572A7", "#AA4643", "#89A54E", "#71588F", "#4198AF", "#DB843D")
)

data <- mutate(data,
               Market_Size = Revenue / Market_Share,
               Competitor_Revenue = Market_Size - Revenue,
               ROI = Revenue / Spend,
               Competitor_ROI = Competitor_Revenue / Competitor_Spend,
               Competitor_Market_Share = 1-Market_Share,
               Market_Size_NY = Market_Size * (1 + Industry_Growth))

