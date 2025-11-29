install.packages("devtools")
library(devtools)
devtools::install_github("janish-parikh/ZTest")
library(HypothesisTesting)

ramen <- read.csv("ramen-ratings.csv")
head(ramen)
ramen_clean <- ramen[ramen$Stars != "Unrated" & ramen$Stars != "",]
ramen_clean$Stars <- as.numeric(ramen_clean$Stars)
ramen_clean <- ramen_clean[!is.na(ramen_clean$Stars),]


  cat("Null Hypothesis (H_0): The average star rating from Japan is the same/lower than USA")
  cat("Alternative Hypothesis (H_a): The average star rating from Japan is greater than the average star rating from the USA")
  mJ <- mean(japan)
  mU <- mean(usa)
  dom <- mJ - mU
  z_test_from_data(ramen_clean, 'Country', 'Stars', 'Japan', 'USA')
  permutation_test(ramen_clean, 'Country', 'Stars', 10000, 'Japan', 'USA')
  
  
  m <- mean(ramen_clean$Stars)
  s <- sd(ramen_clean$Stars) 
  n <- nrow(ramen_clean)
  se <- s / sqrt(n)
  moe <- 1.96 * se
  lower <- m - moe
  upper <- m + moe
  cat("95% Confidence Interval: [", lower, ", ", upper, "]")
  cat("The interval is very narrow (width = ", upper-lower, ")")
  cat("If we repeated this study many times, about 95% of those intervals would contain the true population mean ramen rating")
 

  cat("Null Hypothesis (H_0): The ramen Country and ramen style are independent")
  cat("Alternative Hypothesis (H_a): The ramen Country and ramen style are associated")
  table <- table(ramen_clean$Country, ramen_clean$Style)
  chi_test <- chisq.test(table)
  chi_test
  cat("Since the p-value is very low (< 0.05) we reject the null hypothesis.")
  cat("Country and Style of the ramen is associated and are linked")
  

  cat("belief (B): Country == Japan")
  cat("observation (O): ramen rating >= 4.0")
  n_japan <- nrow(ramen_clean[ramen_clean$Country == "Japan",])
  n_all <- nrow(ramen_clean)
  prior_p <- n_japan / n_all
  prior_o <- prior_p / (1 - prior_p)  
  tp <- nrow(ramen_clean[ramen_clean$Stars >= 4.0 & ramen_clean$Country == "Japan", ]) / nrow(ramen_clean[ramen_clean$Country == "Japan", ])
  fp <- nrow(ramen_clean[ramen_clean$Stars >= 4.0 & ramen_clean$Country != "Japan", ]) / nrow(ramen_clean[ramen_clean$Country != "Japan", ])
  lr <- tp / fp
  post_o <- lr * prior_o
  post_p <- post_o / (1 + post_o)
  cat("The prior odds are ", prior_o, ", the likelihood ratio is ", lr, ", and the posterior odds are ", post_o)
  