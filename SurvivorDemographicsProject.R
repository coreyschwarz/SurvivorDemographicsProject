library(tidyverse)
#Data manipulation to create columns that will be used in analysis
sfsurvivor <- read.csv("data/SurvivorSpoilerFree.csv")
sfsurvivor <- sfsurvivor %>%
  mutate(poc_winner = ifelse(poc == 1 & winner == 1, 1, 0))
sfsurvivor <- sfsurvivor %>%
  mutate(poc_winner = ifelse(winner == 1, ifelse(poc == 1, "POC", "Non-POC"), NA))
sfsurvivor <- sfsurvivor %>%
  filter(num_season != 13 | num_season != 14)
sfsurvivor <- sfsurvivor %>%
  filter(gender != "N") 
sfsurvivor <- sfsurvivor %>%
  mutate(
    age35plus = ifelse(age >= 35, 1, 0),
    top3 = ifelse(finish <= 3, 1, 0),
    bottom3 = ifelse(num_boot <= 3, 1, 0),
    lgbtpoc = ifelse(lgbt == 1 | poc == 1, 1, 0)
  )
sum(sfsurvivor$age < 40)
sum(sfsurvivor$age >= 40)
##POC Castaways Per Season
sfsurvivor <- sfsurvivor %>%
  group_by(num_season) %>%
  mutate(pplperseason = n()) %>%
  ungroup()
#Graphing POC Castaways Per Season
sfsurvivor %>%
  group_by(num_season) %>%
  summarise(num_poc = sum(poc, na.rm = TRUE), total = n()) %>%
  mutate(prop_poc = num_poc / total) %>%
  ggplot(aes(x = num_season, y = prop_poc)) +
  labs(
    x = "Season Number",
    y = "Proportion of Contestants of Color",
    title = "Diversity Across Seasons"
  ) +
  geom_line(color = "chartreuse4", size = 2)
##35+ per season
sfsurvivor %>%
  ggplot(aes(x = num_season, y = age)) + 
  labs(x = "Season Number",
       y = "Age of Contestants",
       title = "Age Diversity Across Seasons") +
  geom_point(color = "chartreuse4") +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue", size = 1.5)
model <- lm(age ~ num_season, data = sfsurvivor %>% filter(num_season != 40))
summary(model)
##LGBT Castaways Per Season
sfsurvivor %>%
  group_by(num_season) %>% 
  summarise(num_lgbt = sum(lgbt, na.rm = TRUE)) %>%
  ggplot(aes(x = num_season, y = num_lgbt)) + 
  labs(x = "Season Number",
       y = "Number of LGBT Contestants",
       title = "Diversity Across Seasons") +
  geom_line(color = "chartreuse4",
            size = 2) 
##POC Winners
winners <- sfsurvivor %>%
  filter(winner == 1) %>%
  group_by(poc) %>%
  summarise(winner_count = n())

# Total cast by POC status (no filter!)
total_cast <- sfsurvivor %>%
  group_by(poc) %>%
  summarise(total_cast = n())

# Combine and calculate win rate
winrate_df <- left_join(winners, total_cast, by = "poc") %>%
  mutate(win_rate = winner_count / total_cast)

# Optional: recode POC for plotting
winrate_df <- winrate_df %>%
  mutate(poc_status = ifelse(poc == 1, "POC", "Non-POC"))

# Plot
ggplot(winrate_df, aes(x = poc_status, y = win_rate, fill = poc_status)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("POC" = "mediumseagreen", "Non-POC" = "mediumpurple")) +  # Apply colors here
  labs(
    x = "POC Status",
    y = "Win Rate (Wins / Cast)",
    title = "Win Rate of POC vs Non-POC Contestants"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


##POC Representation
sfsurvivor %>%
  group_by(poc) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = poc, y = count, fill = poc)) +
  geom_bar(stat = "identity")

##Old Era POC Representation
sfsurvivor %>%
  filter(num_season < 41) %>%
  group_by(poc) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = poc, y = count, fill = poc)) +
  geom_bar(stat = "identity")

##New Era POC Representation
sfsurvivor %>%
  filter(num_season >= 41) %>%
  group_by(poc) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = poc, y = count, fill = poc)) +
  geom_bar(stat = "identity")

##Winners By Gender
sfsurvivor %>%
  filter(winner == 1) %>%  # Only keep winners
  mutate(winold = ifelse(age35plus == 1, "Over 35", "Under 35")) %>% 
  group_by(winold) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = winold, y = count, fill = winold)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Over 35" = "goldenrod", "Under 35" = "steelblue")) +
  labs(x = "Age of Winner", y = "Number of Winners", title = "Number of Older and Younger Winners") +
  theme_minimal() + theme(legend.position = "none")

##New Era Winners
sfsurvivor %>%
  filter(num_season > 40) %>%
  filter(winner == 1) %>%  # Only keep winners
  mutate(wingend = ifelse(gender == "M", "M", "F")) %>% 
  group_by(wingend) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = wingend, y = count, fill = wingend)) +
  geom_bar(stat = "identity") +
  labs(x = "Winner Gender", y = "Number of Winners", title = "Number of Male and Female Winners (New Era)") +
  theme_minimal()

##Old Era Winners
sfsurvivor %>%
  filter(num_season < 41) %>%
  filter(winner == 1) %>%  # Only keep winners
  mutate(wingend = ifelse(gender == "M", "M", "F")) %>% 
  group_by(wingend) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = wingend, y = count, fill = wingend)) +
  geom_bar(stat = "identity") +
  labs(x = "Winner Gender", y = "Number of Winners", title = "Number of Male and Female (Old Era)") +
  theme_minimal()

##First Boot Male/Female
sfsurvivor %>%
  filter(bottom3 == 1) %>%  # Only keep winners
  mutate(femloser = ifelse(gender == "F", "Female", "Male")) %>%  # Create categorical POC status
  group_by(femloser) %>%
  summarise(count = n()) %>%  # Count winners in each category
  ggplot(aes(x = femloser, y = count, fill = femloser)) +
  geom_bar(stat = "identity") +
  labs(x = "Bottom 3 Gender", y = "Number of Bottom 3 Placements") +
  theme_minimal() + theme(legend.position = "none")

#Divide "Old Era" and "New Era" for Logistic Analysis
sfoldsurvivor <- sfsurvivor %>%
  filter(num_season < 41)
sfnewsurvivor <- sfsurvivor %>%
  filter(num_season > 40)

#Compilation of Logistic Models to find the most impactful factors on making
#Top 3 & being voted out 1st, 2nd, or 3rd.
logit_model_all <- glm(top3 ~ gender + poc + age3550 + age50plus +
                     african_american + asian_american +
                     latin_american + lgbt, 
                   data = sfsurvivor, family = binomial)
summary(logit_model_all)
logit_model_old <- glm(top3 ~ gender + poc + age3550 + age50plus +
                         + lgbt, 
                       data = sfoldsurvivor, family = binomial)
summary(logit_model_old)
logit_model_clock_old <- glm(bottom3 ~ gender + poc + age3550 + age50plus +
                          lgbt, 
                       data = sfoldsurvivor, family = binomial)
summary(logit_model_old)
logit_model_new <- glm(top3 ~ gender + poc + age3550 + age50plus +
                         african_american + asian_american +
                         latin_american + lgbt, 
                       data = sfnewsurvivor, family = binomial)
summary(logit_model_new)

sfoldsurvivor <- sfoldsurvivor %>%
  mutate(num_season = factor(num_season))

logit_model_old <- glm(bottom3 ~ gender + age35plus + num_season,
                       data = sfoldsurvivor, family = binomial)
summary(logit_model_old)

logit_model_old <- glm(top3 ~ lgbt, data = sfoldsurvivor, family = binomial)
summary(logit_model_old)

logitmodel <- glm(top3 ~ gender + age35plus + poc,
                  data = sfsurvivor, family = binomial)
summary(logitmodel)

#Ordinal Models using seasons as individual variables
library(MASS)
ordinal_model_all <- polr(as.factor(num_boot) ~ gender + poc + age3550 + age50plus + 
                        african_american + asian_american + 
                        latin_american + jewish + muslim + lgbt + gender * poc, 
                      data = sfsurvivor, method = "logistic")
summary(ordinal_model_all)
ordinal_model_old <- polr(as.factor(num_boot) ~ gender + poc + age3550 + age50plus + 
                            jewish + muslim + lgbt + gender * poc, 
                          data = sfoldsurvivor, method = "logistic")
summary(ordinal_model_old)
ordinal_model_new <- polr(as.factor(num_boot) ~ gender + poc + age3550 + age50plus + 
                            african_american + asian_american + 
                            latin_american + jewish + muslim + lgbt + gender * poc, 
                          data = sfnewsurvivor, method = "logistic")
summary(ordinal_model_new)
sum(sfsurvivor$lgbt)

#Getting the win rate for those above and below the age of 35
#(the median age of Survivor players)
age_winrate_df <- sfsurvivor %>%
  group_by(age35plus) %>%
  summarise(
    total = n(),
    wins = sum(winner == 1),
    win_rate = wins / total
  ) %>%
  mutate(age_group = ifelse(age35plus == 1, "35+", "<35"))

#Graphing the win rate of contestants over and under 35
ggplot(age_winrate_df, aes(x = age_group, y = win_rate, fill = age_group)) +
  geom_bar(stat = "identity") +
  labs(
    x = "Age Group",
    y = "Win Rate (Wins / Cast)",
    title = "Win Rate of Contestants Over and Under Age 35"
  ) +
  scale_fill_manual(values = c("<35" = "skyblue", "35+" = "orange")) +
  theme_minimal() +
  theme(legend.position = "none")

#Getting the rate at which people over and under 35 are booted 1st-3rd
bottom3_age_df <- sfsurvivor %>%
  group_by(age35plus) %>%
  summarise(
    total = n(),
    bottom3_count = sum(bottom3 == 1),
    bottom3_rate = bottom3_count / total
  ) %>%
  mutate(age_group = ifelse(age35plus == 1, "Over 35", "Under 35"))

#Graphing the rate at which people over and under 35 are booted 1st-3rd
ggplot(bottom3_age_df, aes(x = age_group, y = bottom3_rate, fill = age_group)) +
  geom_bar(stat = "identity") +
  labs(
    x = "Bottom 3 Age Group",
    y = "Bottom 3 Rate (Bottom 3 / Cast)",
  ) +
  scale_fill_manual(values = c("Over 35" = "goldenrod", "Under 35" = "steelblue")) +
  theme_minimal() +
  theme(legend.position = "none")

#Graphing the amount of winners over and under the age of 35
sfsurvivor %>%
  filter(winner == 1) %>%  # Only keep winners
  mutate(winold = ifelse(age35plus == 1, "Over 35", "Under 35")) %>% 
  group_by(winold) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = winold, y = count, fill = winold)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Over 35" = "goldenrod", "Under 35" = "steelblue")) +
  labs(x = "Age Group of Winner", y = "Number of Winners", title = "Number of Older and Younger Winners") +
  theme_minimal() + theme(legend.position = "none")

#Getting the proportion of people of color voted out 1st-3rd
bottom3_poc_df <- sfsurvivor %>%
  filter(!is.na(poc)) %>%
  group_by(poc) %>%
  summarise(
    total = n(),
    bottom3_count = sum(bottom3 == 1, na.rm = TRUE),
    bottom3_rate = bottom3_count / total
  ) %>%
  mutate(poc_status = ifelse(poc == 1, "POC", "Non-POC"))

#Graphing the proportion of people of color being voted out 1st-3rd
ggplot(bottom3_poc_df, aes(x = poc_status, y = bottom3_rate, fill = poc_status)) +
  geom_bar(stat = "identity") +
  labs(
    x = "Bottom 3 POC Status",
    y = "Bottom 3 Rate (Bottom 3 / Cast)"
  ) +
  scale_fill_manual(values = c("POC" = "mediumseagreen", "Non-POC" = "mediumpurple")) +
  theme_minimal() +
  theme(legend.position = "none")




