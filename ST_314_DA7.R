library(tidyverse)
library(infer)

# Import file
caffeine <- read_csv(file.choose())

# Histogram creation 
ggplot(caffeine, aes(x = consumption))+
  geom_histogram(bins = 20, fill = "blue", color = "black")+
  labs(x = "Consumption", 
       y = "Frequency", 
       title = "Distribution of Caffeine Consumption")

mean(caffeine$consumption)

sd(caffeine$consumption)

se <- (sd(caffeine$consumption))/sqrt(47)
se

test_statistic <- (mean(caffeine$consumption) - 200)/se

test_statistic

df <- 46

1 - pt(test_statistic, df)

t.test(caffeine$consumption, 
       mu = 200, alternative = "greater", 
       conf.level = 1-0.05)

population <- read.csv(file.choose())

alpha <- 0.05

t_star <- qt(1-alpha/2, df)

lower <- mean(caffeine$consumption) - t_star * se
upper <- mean(caffeine$consumption) + t_star * se

mu_co2 <- mean(population$CombCO2)
mu_co2

n <- 45
sample <- population %>%
  sample_n(size = n)

mean(sample$CombCO2)
sd(sample$CombCO2)
se2 <- (sd(sample$CombCO2)/ sqrt(45))

test_stat <- (mean(sample$CombCO2) - mu_co2)/ se2
test_stat

df1 <- 44

p_value <- 2*(1-pt(abs(test_stat), df1))
p_value

sample_means45 <- population %>%
  rep_sample_n(size = n, reps = 1000, replace = TRUE) %>%
  group_by(replicate) %>%
  summarise(mean = mean(CombCO2), sd = sd(CombCO2))

ggplot(sample_means45, aes(x = mean))+
  geom_histogram(bins = 50, fill = "blue", color = "black")+
  labs(x = "Mean", 
       y = "Frequency", 
       title = "Distribution of 10,000 sample means")

sample_means45 <- sample_means45 %>%
  mutate(t = (mean-mu_co2)/(sd/sqrt(n)))

ggplot(sample_means45, aes(x = t))+
  geom_histogram(bins = 50, fill = "blue", color = "black")+
  labs(x = "t-stat", 
       y = "Frequency", 
       title = "Distribution of 10,000 t-test statistics")

sample_means45 <- sample_means45 %>%
  mutate(p_val = 2*(1-pt(abs(t), 44)))

ggplot(sample_means45, aes(x = p_val)) + 
  geom_histogram(binwidth = 0.05, 
                 boundary = 0, 
                 color = "black",
                 fill = c(rep("#D55E00", 1), rep("#999999", 19))) + 
  labs(x = "p-values", 
       title = "Distribution of p-values from 10000 \nRandom Samples from the Population")

mean(sample_means45$p_val <= 0.05) * 100
