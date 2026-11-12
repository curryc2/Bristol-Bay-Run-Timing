library (here)
library (lubridate)
library (dplyr)
library(ncdf4)

here()#Bristol-Bay-Run-Timing base working directory 

brood <- read.csv(here("data/AgeComp.csv"))

O2_prop <- brood %>% dplyr::select(-broodYr) %>%
  filter(retYr >= 1990, retYr <= 2025) %>%
  group_by(retYr) %>%
  summarise(
    O2_return = sum(ret[oAge == 2], na.rm = TRUE),
    total_return = sum(ret, na.rm = TRUE),
    prop_O2 = O2_return / total_return,
    .groups = "drop"
  )

prop_O2 <- O2_prop %>%
  dplyr::select(YEAR = retYr, prop_O2)
