# MTH6134 Question 3: playing time in the Midland Premier League
# Reproduces every number in the one-page report.
# Keep this file in the same folder as league_players.csv, then click Source.
# Uses base R only (no packages).

players <- read.csv("league_players.csv")
players$position <- relevel(factor(players$position), ref = "DEF")
mins <- players$minutes_played

# == Data and initial comparisons ==
nrow(players)                                   # 620 players
summary(mins)                                   # min 105, median 2544, mean 2540, max 3960
sd(mins)                                        # 710
quantile(mins, c(0.25, 0.75))                   # middle half: 2025 to 3058
sum(mins == max(mins))                          # 16 players at the maximum of 3960
table(players$position[mins == max(mins)])      # 12 of them goalkeepers
aggregate(minutes_played ~ position, data = players, FUN = mean)       # GK 3335, DEF 2711, MID 2407, FWD 2108
aggregate(minutes_played ~ training_load, data = players, FUN = mean)  # 2109 at load 1 up to 2803 at load 5

# == Method and model selection ==
# Normal linear model, starting with all six characteristics
full <- lm(minutes_played ~ position + age + training_load +
             prev_injuries + bmi + injured, data = players)

# Backwards elimination: remove one term at a time while AIC falls
m1 <- update(full, . ~ . - injured)
m2 <- update(m1, . ~ . - age)
m3 <- update(m2, . ~ . - bmi)
final <- update(m3, . ~ . - prev_injuries)
AIC(full, m1, m2, m3, final)                    # 9715.19 down to 9707.76

# Partial F-tests: H0 is that the removed coefficient is zero
anova(m1, full)                                 # p = 0.902
anova(m2, m1)                                   # p = 0.815
anova(m3, m2)                                   # p = 0.749
anova(final, m3)                                # p = 0.535

# Removing position or training load would make the model worse
drop1(final, test = "F")                        # both p < 0.001

# == Results ==
summary(final)
confint(final)                                  # Table 1: estimates and 95% intervals

# == Goodness of fit ==
summary(final)$r.squared                        # 0.280
shapiro.test(residuals(final))                  # p = 0.512

# Studentised Breusch-Pagan test (base R version)
aux <- lm(residuals(final)^2 ~ position + training_load, data = players)
bp <- nrow(players) * summary(aux)$r.squared
pchisq(bp, df = 4, lower.tail = FALSE)          # p = 0.168
