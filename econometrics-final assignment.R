#making base for R workplace
setwd("~/desktop")
getwd()
install.packages("dplyr")
library(dplyr)
install.packages("ggplot2")
library(ggplot2)
install.packages("sandwich")
library(sandwich)
install.packages("lmtest")
library(lmtest)
data <- read.csv("plastic_bag_data.csv")

#Q4
{
  #plastic bags
  plot_data <- data %>%
    mutate(
      #defining different status
      Tax_Status = case_when(
        always_taxed == 1 ~ "Always Taxed (DC)",
        never_taxed == 1 ~ "Never Taxed (VA)",
        taxed_after_2012 == 1 ~ "Taxed After 2012 (MD)",
      ),
      #defining time period
      Period = factor(ifelse(post == 1, "Post-Tax", "Pre-Tax"), levels = c("Pre-Tax", "Post-Tax"))
    ) %>%
    #calc %
    group_by(storeid, Tax_Status, Period) %>%
    summarise(usage_rate = mean(useplastic, na.rm = TRUE), .groups = 'drop')
  
  #creating graph
  ggplot(plot_data, aes(x = factor(storeid), y = usage_rate, fill = Tax_Status, alpha = Period)) +
    #create bars
    geom_bar(stat = "identity", position = position_dodge(width = 0.9), color = "black") +
    facet_grid(~ Tax_Status, scales = "free_x", space = "free_x") +
    scale_alpha_manual(values = c("Pre-Tax" = 0.4, "Post-Tax" = 1)) +
    scale_fill_brewer(palette = "Set1") +
    #defining titles
    labs(
      title = "Plastic Bag Usage pre/post Taxes",
      x = "Store ID",
      y = "Precentage of using plastic bags",
      alpha = "Time Period"
    ) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent)
}
{
  #reusable bags
  plot_data_reuse <- data %>%
    mutate(
      #defining different status
      Tax_Status = case_when(
        always_taxed == 1 ~ "Always Taxed (DC)",
        never_taxed == 1 ~ "Never Taxed (VA)",
        taxed_after_2012 == 1 ~ "Taxed After 2012 (MD)",
      ),
      # defining time period
      Period = factor(ifelse(post == 1, "Post-Tax", "Pre-Tax"), levels = c("Pre-Tax", "Post-Tax"))
    ) %>%
    #calc %
    group_by(storeid, Tax_Status, Period) %>%
    summarise(reuse_rate = mean(usereuse, na.rm = TRUE), .groups = 'drop')
  
  #creating graph
  ggplot(plot_data_reuse, aes(x = factor(storeid), y = reuse_rate, fill = Tax_Status, alpha = Period)) +
    # create bars
    geom_bar(stat = "identity", position = position_dodge(width = 0.9), color = "black") +
    facet_grid(~ Tax_Status, scales = "free_x", space = "free_x") +
    scale_alpha_manual(values = c("Pre-Tax" = 0.4, "Post-Tax" = 1)) +
    scale_fill_brewer(palette = "Set1") +
    #defining titles
    labs(
      title = "Reusable Bag Usage pre/post Taxes",
      x = "Store ID",
      y = "Precentage of using reusable bags",
      alpha = "Time Period"
    ) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent)
}


# Q5
{
  #reusable bags
  without_taxes_data <- data %>%
    #creating new data
    filter(
      always_taxed == 0,
      !(taxed_after_2012 == 1 & post == 1)
    ) %>%
    mutate(
      Bonus_Status = ifelse(bonus == 1, "Offers bonus", "No bonus"),
      Store_Factor = factor(storeid)
    ) %>%
    #calc avg
    group_by(Store_Factor, Bonus_Status) %>%
    summarise(reuse_rate = mean(usereuse, na.rm = TRUE), .groups = 'drop')
  
  #creating graph
  ggplot(without_taxes_data, aes(x = Store_Factor, y = reuse_rate, fill = Bonus_Status)) +
    # create bars
    geom_bar(stat = "identity", color = "black", width = 0.9) +
    scale_fill_manual(values = c("Offers bonus" = "blue", "No bonus" = "red")) +
    #defining titles
    labs(
      title = "Reusable Bag Usage pre/post Bonus",
      x = "Store ID",
      y = "Precentage of using reusable bags",
    ) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent)
}
{
  #plastic bags
  without_taxes__data_plastic <- data %>%
    #creating new data
    filter(
      always_taxed == 0,
      !(taxed_after_2012 == 1 & post == 1)
    ) %>%
    mutate(
      Bonus_Status = ifelse(bonus == 1, "Offers bonus", "No bonus"),
      Store_Factor = factor(storeid)
    ) %>%
    #calc avg (changed to useplastic)
    group_by(Store_Factor, Bonus_Status) %>%
    summarise(plastic_rate = mean(useplastic, na.rm = TRUE), .groups = 'drop')
  
  #creating graph
  ggplot(without_taxes__data_plastic, aes(x = Store_Factor, y = plastic_rate, fill = Bonus_Status)) +
    #create bars
    geom_bar(stat = "identity", color = "black", width = 0.9) +
    scale_fill_manual(values = c("Offers bonus" = "blue", "No bonus" = "red")) +
    #defining titles
    labs(
      title = "Plastic Bag Usage pre/post Bonus",
      x = "Store ID",
      y = "Precentage of using plastic bags",
    ) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent)
}

#Q6
{
  clean_data <- data %>%
    filter(
      always_taxed == 0,
      !(taxed_after_2012 == 1 & post == 1)
    )
  
  # regression on clean data, with no taxes
  regression_data <- data %>%
    filter(
      always_taxed == 0,
      !(taxed_after_2012 == 1 & post == 1)
    )
  model_Q6 <- lm(useplastic ~ bonus, data = regression_data)
  summary(model_Q6)
}

#Q7
{
  model_Q7 <- lm(useplastic ~ bonus + female + bonus * female, data = regression_data)
  summary(model_Q7)
}

#Q11
{
  vars_to_check <- c("female", "white", "black", "othrace", "noon", "aft", "night")

  #create a new empty table
  results <- data.frame(
    Characteristic = vars_to_check,
    Mean_Bonus_1 = NA,
    Mean_Bonus_0 = NA,
    Difference = NA,
    Std_Error = NA,
    P_value = NA
  )
  #calc means for every group
  for (i in 1:length(vars_to_check)) {
    var <- vars_to_check[i]
    results$Mean_Bonus_1[i] <- mean(data[[var]][data$bonus == 1])
    results$Mean_Bonus_0[i] <- mean(data[[var]][data$bonus == 0])
    
    #regression on bonus
    model <- lm(as.formula(paste(var, "~ bonus")), data = data)
    res_summary <- summary(model)
    
    results$Difference[i] <- res_summary$coefficients[2, "Estimate"]
    results$Std_Error[i] <- res_summary$coefficients[2, "Std. Error"]
    results$P_value[i] <- res_summary$coefficients[2, "Pr(>|t|)"]
  }
  print(results)
}

#Q13
{
  model_Q13 <- lm(useplastic ~ bonus + female + black + othrace + aft + night, data = regression_data)
  summary(model_Q13)
}

#Q14
{
  #calc cov with clustering
  vcov_clustered <- vcovCL(model_Q13, cluster = ~storeid)
  results_summary <- summary(model_Q13)
  results_summary$coefficients <- coeftest(model_Q13, vcov = vcov_clustered)
  
  # show clustered table
  clustered_results <- coeftest(model_Q13, vcov = vcov_clustered)
  print(clustered_results)
}

#Q15
{
  #sorting data base
  data_Q15 <- subset(data, always_taxed == 0)
  
  #regression
  model_Q15 <- lm(useplastic ~ taxed_after_2012 + post + taxed_after_2012*post, data = data_Q15)
  
  #clustering
  vcov_Q15 <- vcovCL(model_Q15, cluster = ~storeid)
  results_Q15 <- coeftest(model_Q15, vcov = vcov_Q15)
  print(results_Q15)
}

#Q16
{
  #sorting a new data base
  data_Q16 <- subset(data, never_taxed == 0)
  
  #regression
  model_Q16 <- lm(useplastic ~ taxed_after_2012 + post + taxed_after_2012*post, data = data_Q16)
  
  #clustering
  vcov_Q16 <- vcovCL(model_Q16, cluster = ~storeid)
  results_Q16 <- coeftest(model_Q16, vcov = vcov_Q16)
  print(results_Q16)
}
