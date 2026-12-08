################################################################################
##        Exploratory Data Analysis: THE DATA DETECTIVE  (12/8/2026)
################################################################################
## Last week you turned raw salamander captures into a clean file. Clean is
## not the same as READY TO MODEL. This week you're a data detective: before
## anyone runs a test, you look for the clues that tell you whether the
## planned analysis will actually work.
##
## THE CASE FILE: data/clean/site_visits.csv
##   One row = one night survey at one site. 88 visits, 2023-2024.
##   Same 4 habitats as the salamander data you cleaned last week.
##
##   visit_id        V001, V002, ...
##   site_id         VP01 = Vernal Pool site 1, WL = Wetland, UF = Upland
##                   Forest, ST = Stream
##   habitat         Vernal Pool, Wetland, Upland Forest, Stream
##   date, season, year
##   rain_24h_mm     rain in the 24 hours before the survey (mm)
##   air_temp_c      air temperature at the start of the survey (C)
##   water_temp_c    water temperature at the survey point (C)
##   canopy_pct      canopy cover over the site (%)
##   water_depth_cm  water depth at the survey point (cm)
##   n_captured      number of salamanders captured  <-- RESPONSE VARIABLE
##
## THE SUSPECT: a (made-up) analysis plan written back in October:
##   "1. Compare mean captures among the 4 habitats with a one-way ANOVA.
##    2. Use linear regression to test whether water depth, canopy cover,
##       and water temperature predict the number of captures."
##
## YOUR JOB: decide whether this plan fits the data. Keep EDA_checklist.md
## open next to this script and fill it in as you go.
##
## You won't finish every case in class, and that's fine. Your breakout
## room does ONE case. The rest is commented so you can finish on your own.
################################################################################


## ---- 0. Setup ----------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(readr)

visits <- read_csv("data/clean/site_visits.csv", show_col_types = FALSE)

################################################################################
## CASE 0: First look at the scene (in zoom)
################################################################################
glimpse(visits)
summary(visits)

## How many NAs are in each column?
colSums(is.na(visits))

## ## YOUR TURN: two columns have 24 NAs each. Which habitat are they from?
## Fill in the blank with the column name, then run it.
visits %>%
  filter(is.na(___)) %>%
  count(habitat)

## ## Is this "missing data" (someone forgot to write it down)?


################################################################################
## CASE 1: Meet the response variable  (in zoom)
################################################################################
## BEFORE you run the next plot, type in the Zoom chat (don't
## hit Enter until you hear "go"): what shape will the histogram of
## n_captured be? Where will the tallest bar be?
# plot of the number of salamanders captured by the number of visits 
ggplot(visits, aes(x = n_captured)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  theme_minimal() +
  labs(title = "Salamanders captured per visit", x = "Number captured", y = "Number of visits")

## How many visits caught ZERO salamanders?
sum(visits$n_captured == 0)        # how many
mean(visits$n_captured == 0)       # what proportion (TRUE counts as 1)

## ## YOUR TURN: what proportion of visits were zeros IN EACH HABITAT?
## Use group_by() + summarise(), like in Lesson 3.
visits %>%
  group_by(___) %>%
  summarise(
    n_visits   = n(),
    prop_zeros = mean(n_captured == 0)
  )

## ## ANOVA and linear regression assume the response is roughly
## Normal (bell-shaped) within each group. Does n_captured look like that?
## What kind of numbers are these? Can you ever catch -2 or 3.7 salamanders?


################################################################################
## BREAKOUT ROOMS: each room takes ONE case (15 min)
##   1. One person shares their screen and leads; everyone else helps.
##   2. Run the code, fill the blank, answer the DISCUSS question.
##   3. Save ONE figure (Section 6) and write a 2-sentence finding in the
##      checklist: "We found ___. This matters for the plan because ___."
##   4. Pick a reporter for the 3-minute report-back.
################################################################################


################################################################################
## CASE 2 (ROOM 1): The uneven groups
################################################################################
## How many visits does each habitat have?
count(visits, habitat)

## Break it down by season and year too.
visits %>%
  count(habitat, season, year)

## A picture of sampling effort. Each tile is one habitat x season x year
## combination; the number is how many visits it got. Blank = never surveyed.
visits %>%
  count(habitat, season, year) %>%
  ggplot(aes(x = season, y = habitat, fill = n)) +
  geom_tile(color = "white") +
  geom_text(aes(label = n)) +
  facet_wrap(~year) +
  scale_fill_gradient(low = "grey90", high = "steelblue") +
  theme_minimal() +
  labs(title = "Sampling effort: visits per habitat, season, and year",
       x = "Season", y = NULL, fill = "Visits")

## ## YOUR TURN: when was the Stream site surveyed? Filter to just the Stream
## visits and look at the dates.
visits %>%
  filter(habitat == ___) %>%
  select(visit_id, site_id, date, season, n_captured)

## ## DISCUSS:
##  - The plan compares mean captures among 4 habitats. Is it fair to compare
##    Stream (5 visits, one spring) to Vernal Pool (39 visits, every season)?
##  - Most captures happen in spring. If Stream was only visited in spring,
##    would its average look too high, too low, or about right?
##  - How many SITES does each habitat have? (count(visits, habitat, site_id))
##    Are 39 visits to 4 vernal pools really 39 independent samples?


################################################################################
## CASE 3 (ROOM 2): The suspicious night
################################################################################
## Boxplots by habitat. Points beyond the whiskers are possible outliers.
ggplot(visits, aes(x = habitat, y = n_captured)) +
  geom_boxplot(fill = "lightgreen") +
  theme_minimal() +
  labs(title = "Captures per visit by habitat", x = NULL, y = "Number captured")

## Who's the suspect? Sort from biggest to smallest and look at the top rows.
visits %>%
  arrange(desc(n_captured)) %>%
  slice_head(n = 5)

## Last week you FLAGGED impossible values and decided what to do with them.
## Is this one impossible, or just unusual? Look for an explanation in the
## other columns. 
ggplot(visits, aes(x = rain_24h_mm, y = n_captured, color = habitat)) +
  geom_point(size = 3, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Captures vs. rain in the previous 24 hours",
       x = "Rain in previous 24 h (mm)", y = "Number captured", color = "Habitat")

## ## YOUR TURN: how much does this ONE night change the Vernal Pool mean?
## Fill in the visit_id of the suspicious night.
visits %>%
  filter(habitat == "Vernal Pool") %>%
  summarise(mean_all = mean(n_captured), median_all = median(n_captured))

visits %>%
  filter(habitat == "Vernal Pool", visit_id != ___) %>%
  summarise(mean_without = mean(n_captured), median_without = median(n_captured))

## ## DISCUSS:
##  - Real animal behavior or a data-entry error? What's your evidence?
##  - Should it be deleted? What would you do, and what would you
##    write in the README?
##  - Which changed more when you removed it, the mean or the median? Why?


################################################################################
## CASE 4 (ROOM 3): The tangled predictors
################################################################################
## The plan puts water depth, canopy cover, AND water temperature in one model.
## Are any of those predictors telling us the same thing?
ggplot(visits, aes(x = canopy_pct, y = water_temp_c)) +
  geom_point(size = 3, alpha = 0.7, color = "darkorange") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  theme_minimal() +
  labs(title = "Canopy cover vs. water temperature",
       x = "Canopy cover (%)", y = "Water temperature (C)")

## The correlation coefficient (r) runs from -1 to 1. Near 0 = unrelated.
## use = "complete.obs" skips the rows with NA (the Upland Forest visits).
cor(visits$canopy_pct, visits$water_temp_c, use = "complete.obs")

## ## YOUR TURN: check the other predictor pairs from the plan. Fill in the
## blanks so you get canopy vs. depth and depth vs. water temperature.
cor(visits$canopy_pct, visits$___, use = "complete.obs")
cor(visits$water_depth_cm, visits$___, use = "complete.obs")

## Shortcut: a correlation table of every numeric predictor at once.
visits %>%
  select(rain_24h_mm, air_temp_c, water_temp_c, canopy_pct, water_depth_cm) %>%
  cor(use = "complete.obs") %>%
  round(2)

## ## DISCUSS:
##  - Which pair is strongly related? Why might that be true biologically?
##  - If two predictors move together, can a model tell which one is
##    "really" affecting salamanders? What would you do: keep one, and which?
##  - Bonus: air_temp_c and water_temp_c both change with SEASON. Color the
##    scatterplot by season. What do you see?


################################################################################
## CASE 5: The twist  (all together, after the room reports)
################################################################################
## We set the Big Night aside for this plot so it doesn't squash the y-axis.
## (We are NOT deleting it from the data. Case 3 explains why.)
## Upland Forest has no water depth, so it drops out of this plot.
no_big_night <- visits %>% filter(visit_id != "V044")

## Step 1: one trend line for all the data. Deeper water = ___ salamanders?
ggplot(no_big_night, aes(x = water_depth_cm, y = n_captured)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  theme_minimal() +
  labs(title = "Captures vs. water depth (all habitats together)",
       x = "Water depth (cm)", y = "Number captured")

## PREDICT: what will happen when we draw a separate line for each habitat?

## Step 2: same data, colored by habitat, one line per habitat.
## (Global vs. local mapping from Lesson 3: color is global here, so
## geom_smooth() draws one line per habitat.)
ggplot(no_big_night, aes(x = water_depth_cm, y = n_captured, color = habitat)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(title = "Captures vs. water depth, by habitat",
       x = "Water depth (cm)", y = "Number captured", color = "Habitat")

## ## The overall line and the within-habitat lines point in
## OPPOSITE directions. Which one answers the biological question "do
## salamanders prefer deeper water"? What does this mean for a model that
## includes depth but not habitat?


################################################################################
## CASE CLOSED: the verdict on the October plan
################################################################################
## For each clue, write in the checklist what it means for the plan:
##   Case 0  NAs in depth & water temp   ->
##   Case 1  Counts with lots of zeros    ->
##   Case 2  Uneven groups & seasons      ->
##   Case 3  The Big Night                ->
##   Case 4  Tangled predictors           ->
##   Case 5  The twist                    ->
##
## You don't need to know the fix yet. Naming the problem is the skill.
## Spoiler: there are models built for count data and for "habitat matters
## too." We'll meet them when you plan your own analyses.


################################################################################
## SECTION 6: Save your evidence
################################################################################
## ggsave() saves the most recently displayed plot. Run your room's best
## figure FIRST, then run ggsave() right after it with a name that says what
## it shows. bg = "white" keeps the background from turning see-through.
dir.create("figures", showWarnings = FALSE)
#ggsave("figures/case2_sampling_effort.png", width = 7, height = 4, dpi = 300, bg = "white")

## Then commit & push from the Git tab, like last week:
## "Add EDA figure and checklist for Case __"
