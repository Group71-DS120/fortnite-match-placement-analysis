# 7COM1079 Team Research and Development Project - Group 71
# Dataset: ds120 Fortnite Statistics
# Rq: Is there a difference in the mean Damage to Players betwen Fortnite games played sober and games played high?
# H0: There is no difference in the mean Damage to Players between Fortnite games played sober and games played high.
# H1: There is a difference in the mean Damage to Players between Fortnite games played sober and games played high.

# ---- 1. Load the data (CSV must be in the same folder as this script) ----
df <- read.csv("Fortnite Statistics.csv")

# Rename the two variables needed for the RQ (column 4 and column 15)
names(df)[4] <- "MentalState"
names(df)[15] <- "Damage"

# ---- 2. Boxplot (main plot for a comparison of means RQ) ----
# Compares Damage to Players between the sober and high groups
boxplot(Damage~MentalState, data=df, main="Damage to Players: Sober vs High",
        xlab="Mental State", ylab="Damage to Players (hit points)",
        col=c("orange","lightblue"))

# Legend explains the parts of the boxplot
legend("top", legend = c("Box = middle 50% of games", "Line = median", "Circles = outliers"),
       bty = "n")
       
# Split the data into the two groups
sober <- subset(df, MentalState == "sober")
high <- subset(df, MentalState == "high")

# ---- 3. Histograms with a normal curve (to check if the data is normal) ----
# Histogram for sober games
y <- sober$Damage
h <- hist(y, breaks = 7, freq = TRUE, main="Damage to Players: Sober Games",
          xlab="Damage to Players (hit points)", ylab="Frequency")
          
# Draw a normal curve using the mean and sd of the sober group
x <- seq(min(y), max(y), length = 100)
y1 <- dnorm(x, mean=mean(y), sd=sd(y))

# Scale the curve to match the frequency (height) of the bars
box.size <- diff(h$mids[1:2]) * length(y)
y1 <- y1 * box.size
lines(x, y1, col="blue")

# Legend explains the bars and the curve
legend("topright", legend = c("Number of games", "Normal curve"),
       fill = c("grey", NA), border = c("black", NA),
       lty = c(NA, 1), col = c(NA, "blue"), bty = "n")

# Histogram for high games (same steps as above)
y <- high$Damage
h <- hist(y, breaks = 7, freq = TRUE, main="Damage to Players: High Games",
          xlab="Damage to Players (hit points)", ylab ="Frequency")
x <- seq(min(y), max(y), length = 100)
y1 <- dnorm(x, mean=mean(y), sd=sd(y))
box.size <- diff(h$mids[1:2]) * length(y)
y1 <- y1 * box.size
lines(x, y1, col="blue")
legend("topright", legend = c("Number of games", "Normal curve"),
       fill = c("grey", NA), border = c("black", NA),
       lty = c(NA, 1), col = c(NA, "blue"), bty = "n")

# ---- 4. Normality check (decides which test to use) ----
# p < 0.05 means the data is not normally distributed
shapiro.test(sober$Damage)
shapiro.test(high$Damage)

# ---- 5. Hypothesis test ----
# Both groups are not normal, so the non-parametric Wilcoxon rank-sum
# (Mann-Whitney U) test is used instead of a t-test.
# exact = FALSE because some damage values are tied.
# If p < 0.05, reject H0. If p >= 0.05, do not reject H0.
wilcox.test(Damage~MentalState, data=df, exact = FALSE)

