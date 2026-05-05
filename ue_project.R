#==============================================================================
# Libraries
#==============================================================================

library(ggplot2)
library(scales)
library(ineq)
library(tidyr)
library(dplyr)
library(readr)
library(lmtest)
library(sandwich)

#==============================================================================
# Data Importer
#==============================================================================

get_script_path <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  script_path <- sub(file_arg, "", args[grep(file_arg, args)])
  
  if (length(script_path) > 0) {
    return(dirname(normalizePath(script_path)))
  }
  
  # fallback for RStudio
  if (requireNamespace("rstudioapi", quietly = TRUE)) {
    return(dirname(rstudioapi::getActiveDocumentContext()$path))
  }
  
  stop("Cannot determine script path.")
}

setwd(get_script_path())
cat("Working directory set to:", getwd(), "\n")

# Create output directory
if (!dir.exists("output")) {
  dir.create("output")
}

# Start writing output to file
sink("output/output.txt")

df <- readr::read_csv("ue_project.csv", show_col_types = FALSE)

#==============================================================================
# Top/Bottom Extractor
#==============================================================================

top_bottom <- function(data, variable, n = 5) {
  
  var <- rlang::ensym(variable)
  
  bind_rows(
    
    # Top n
    data %>%
      arrange(desc(!!var)) %>%
      slice(1:n) %>%
      select(dep, !!var) %>%
      mutate(group = "Top"),
    
    # Bottom n (shown high → low)
    data %>%
      arrange(!!var) %>%
      slice(1:n) %>%
      arrange(desc(!!var)) %>%
      select(dep, !!var) %>%
      mutate(group = "Bottom")
  )
}


#==============================================================================
# Density Analysis
#==============================================================================

cat("\n===============================================================================\n")
cat("DENSITY ANALYSIS\n")
cat("===============================================================================\n\n")

cat("Average Population in 2026:\n")
print(mean(df$n_people_2026, na.rm = TRUE))
cat("\n")

cat("Average Population Density in 2022:\n")
print(mean(df$pop_den_2022, na.rm = TRUE))
cat("\n")

cat("Top and Bottom 5 Départements by Population:\n")
print(top_bottom(df,n_people_2026))
cat("\n")

cat("Top and Bottom 5 Départements by Population Density:\n")
print(top_bottom(df,pop_den_2022))
cat("\n")

pop_histogram = ggplot(df, aes(x = pop_den_2022)) +
  geom_histogram(
    aes(y = after_stat(count)),
    bins = 30,
    color = "white",
    fill = "darkblue",
    alpha = 0.7
  ) +
  geom_vline(aes(xintercept = mean(pop_den_2022, na.rm = TRUE), color = "Mean"),
             linetype = "dashed", linewidth = 1) +
  geom_vline(aes(xintercept = median(pop_den_2022, na.rm = TRUE), color = "Median"),
             linetype = "dashed", linewidth = 1) +
  theme_light() +
  labs(
    title = "Distribution of Population Density (2022)",
    x = "Population Density (people/km²)",
    y = "Count",
    color = NULL
  ) +
  scale_x_continuous(labels = scales::comma) +
  scale_color_manual(values = c("Mean" = "red", "Median" = "orange")) +
  theme(legend.position = "top")

pop_histogram
ggsave("output/pop_histogram.png", pop_histogram, width = 8, height = 6, dpi = 300)

pop_density_boxplot <- ggplot(
  df %>% 
    select(n_people_2026, pop_den_2022) %>%
    pivot_longer(cols = everything(),
                 names_to = "metric_type",
                 values_to = "value") %>%
    mutate(metric_type = recode(metric_type,
                                "n_people_2026" = "Population (2026)",
                                "pop_den_2022" = "Population Density (2022)")),
  aes(x = "", y = value, fill = metric_type)
) +
  geom_boxplot(alpha = 0.7) +
  theme_light() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "none"
  ) +
  labs(
    title = "Distribution of Population and Density",
    x = NULL,
    y = "Value",
    fill = NULL
  ) +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_manual(values = c("Population (2026)" = "darkblue", 
                                "Population Density (2022)" = "darkorange")) +
  facet_wrap(~ metric_type, scales = "free_y")

pop_density_boxplot
ggsave("output/pop_density_boxplot.png", pop_density_boxplot, width = 10, height = 6, dpi = 300)

#==============================================================================
# Nominal Labor Income Analysis
#==============================================================================

cat("\n===============================================================================\n")
cat("NOMINAL LABOR INCOME ANALYSIS\n")
cat("===============================================================================\n\n")

cat("Top and Bottom 5 Départements by Monthly Nominal Labor Income (2023):\n")
print(top_bottom(df,salary_2023))
cat("\n")

cat("Average Monthly Nominal Labor Income in France (2023):\n")
print(mean(df$salary_2023, na.rm = TRUE))
cat("\n")

salary_boxplot <- ggplot(df, aes(x = "", y = salary_2023)) +
  geom_boxplot(fill = "darkblue", alpha = 0.6) +
  theme_light() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  ) +
  labs(
    title = "Distribution of Monthly Nominal Labor Income (2023)",
    y = "Monthly Nominal Labor Income (€)",
    x = NULL
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€"))

salary_boxplot
ggsave("output/salary_boxplot.png", salary_boxplot, width = 8, height = 6, dpi = 300)

salary_on_logden = ggplot(df, aes(logden, salary_2023)) +
  geom_point(color = "darkblue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red") +
  theme_light() +
  labs(
    y = "Monthly Nominal Labor Income (2023)",
    x = "Log of Population Density"
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€"))


salary_on_logden
ggsave("output/salary_on_logden.png", salary_on_logden, width = 8, height = 6, dpi = 300)

cat("\nRegression: Salary ~ Log(Density):\n")
regsalary = lm(salary_2023~logden, data=df)
cat("Number of observations:", nobs(regsalary), "\n\n")
print(summary(regsalary))
cat("\n")

#==============================================================================
# Housing Costs Analysis
#==============================================================================

cat("\n===============================================================================\n")
cat("HOUSING COSTS ANALYSIS\n")
cat("===============================================================================\n\n")

housing_on_logden = ggplot(df, aes(logden, rent_50sqm)) +
  geom_point(color = "darkblue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red") +
  theme_light() +
  labs(
    y = "Monthly Nominal Rent (50sqm)",
    x = "Log of Population Density"
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€"))

housing_on_logden
ggsave("output/housing_on_logden.png", housing_on_logden, width = 8, height = 6, dpi = 300)

cat("Regression: Rent (50sqm) ~ Log(Density):\n")
reghousing = lm(rent_50sqm~logden, data=df)
cat("Number of observations:", nobs(reghousing), "\n\n")
print(summary(reghousing))
cat("\n")

#==============================================================================
# Disposable Income Analysis
#==============================================================================

cat("\n===============================================================================\n")
cat("DISPOSABLE INCOME ANALYSIS\n")
cat("===============================================================================\n\n")

salaries_on_logden <- ggplot(df, aes(x = logden)) +
  geom_point(shape = 21, aes(y = salary_2023, fill = "Gross income"), alpha = 0.6) +
  geom_point(shape = 22, aes(y = disp_income, fill = "Net income"),   alpha = 0.6) +
  geom_smooth(aes(y = salary_2023), method = "lm", se = FALSE, color = "red") +
  geom_smooth(aes(y = disp_income),  method = "lm", se = FALSE, color = "orange") +
  theme_light() +
  labs(
    y = "Income",
    x = "Log of Population Density",
    color = NULL,
    fill= NULL
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€")) +
  scale_fill_manual(values = c("Gross income" = "darkblue",
                                "Net income"   = "darkgreen"))

dispincome_on_logden <- ggplot(df, aes(x = logden, y = disp_income)) +
  geom_point(color = "darkgreen", alpha = 0.6) +
  geom_smooth(method = "lm", color = "orange") +
  theme_light() +
  labs(
    y = "Disposable Income",
    x = "Log of Population Density"
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€"))


disp_histogram = ggplot() +
  geom_histogram(
    data = df,
    aes(x = disp_income, y = after_stat(density)),
    color = "darkblue",
    fill = "darkblue",
    alpha = 0.4,
    bins = 50
  ) +
  geom_histogram(
    data = df,
    aes(x = salary_2023, y = after_stat(density)),
    color = "darkred",
    fill = "darkred",
    alpha = 0.4,
    bins = 50
  ) +
  theme_light() +
  labs(
    y = "Density",
    x = "Income"
  )

disp_boxplot <- ggplot(
  df %>% pivot_longer(c(disp_income, salary_2023),
                      names_to = "income_type",
                      values_to = "amount") %>%
    mutate(income_type = recode(income_type,
                                "disp_income" = "Disposable Income",
                                "salary_2023" = "Gross Salary")),
  aes(income_type, amount, fill = income_type)
) +
  geom_boxplot(alpha = 0.7) +
  theme_light() +
  theme(legend.position = "none") +
  labs(
    title = "Distribution of Income Types",
    x = NULL,
    y = "Monthly Income (€)"
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€")) +
  scale_fill_manual(values = c("Disposable Income" = "darkgreen", 
                                "Gross Salary" = "darkblue"))

disp_boxplot
ggsave("output/disp_boxplot.png", disp_boxplot, width = 8, height = 6, dpi = 300)

# 1) Clean data and create population-weighted vectors
df_clean <- df %>% 
  filter(!is.na(disp_income) & !is.na(salary_2023) & !is.na(n_people_2026)) %>%
  mutate(weight = round(n_people_2026 / 1000))  # Scale down for memory efficiency

# Create weighted income vectors by replicating each département's income by population
disp_weighted <- rep(df_clean$disp_income, times = df_clean$weight)
gross_weighted <- rep(df_clean$salary_2023, times = df_clean$weight)

# 2) Compute population-weighted Lorenz curves
Lc_disp  <- Lc(disp_weighted)
Lc_gross <- Lc(gross_weighted)

# 3) Put into a tidy data frame for ggplot
lorenz_df <- bind_rows(
  tibble(p = Lc_disp$p,  L = Lc_disp$L,  type = "Disposable income"),
  tibble(p = Lc_gross$p, L = Lc_gross$L, type = "Gross salary")
)

# 4) Plot
lorentz = ggplot(lorenz_df, aes(x = p, y = L, color = type)) +
  geom_line(linewidth = 1.1, alpha=0.4) +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  coord_equal() +
  theme_light() +
  labs(
    x = "Cumulative population share",
    y = "Cumulative income share",
    color = NULL,
    title = "Lorenz Curves: Gross vs Disposable Nominal Income"
  )

lorentz
ggsave("output/lorentz.png", lorentz, width = 8, height = 6, dpi = 300)
disp_histogram
ggsave("output/disp_histogram.png", disp_histogram, width = 8, height = 6, dpi = 300)
salaries_on_logden
ggsave("output/salaries_on_logden.png", salaries_on_logden, width = 8, height = 6, dpi = 300)
dispincome_on_logden
ggsave("output/dispincome_on_logden.png", dispincome_on_logden, width = 8, height = 6, dpi = 300)

cat("Gini's Index - Gross Salary (Unweighted):\n")
print(ineq(df$salary_2023, type = "Gini", na.rm = TRUE))
cat("\n")

cat("Gini's Index - Gross Salary (Population-Weighted):\n")
print(ineq(gross_weighted, type = "Gini"))
cat("\n")

cat("Gini's Index - Disposable Income (Unweighted):\n")
print(ineq(df$disp_income, type = "Gini", na.rm = TRUE))
cat("\n")

cat("Gini's Index - Disposable Income (Population-Weighted):\n")
print(ineq(disp_weighted, type = "Gini"))
cat("\n")

cat("Regression: Disposable Income ~ Log(Density):\n")
regdisp = lm(disp_income ~ logden, data = df)
cat("Number of observations:", nobs(regdisp), "\n\n")
print(summary(regdisp))
cat("\n")

#==============================================================================
# Classical Amenities Analysis
#==============================================================================

cat("\n===============================================================================\n")
cat("CLASSICAL AMENITIES ANALYSIS\n")
cat("===============================================================================\n\n")

dispincome_amenities_on_logden <- ggplot(df, aes(x = logden)) +
  geom_point(shape = 21, aes(y = amenities, fill = "Amenities"), alpha = 0.6) +
  geom_point(shape = 22, aes(y = disp_income, fill = "Net income"),   alpha = 0.6) +
  geom_smooth(aes(y = amenities), method = "lm", se = FALSE, color = "darkcyan") +
  geom_smooth(aes(y = disp_income),  method = "lm", se = FALSE, color = "orange") +
  theme_light() +
  labs(
    y = "Income",
    x = "Log of Population Density",
    color = NULL,
    fill= NULL
  ) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "€")) +
  scale_fill_manual(values = c("Amenities" = "purple",
                               "Net income"   = "darkgreen"))

dispincome_amenities_on_logden
ggsave("output/dispincome_amenities_on_logden.png", dispincome_amenities_on_logden, width = 8, height = 6, dpi = 300)

cat("Regression: Amenities ~ Log(Density):\n")
regamenities = lm(amenities ~ logden, data = df)
cat("Number of observations:", nobs(regamenities), "\n\n")
print(summary(regamenities))
cat("\n")

#==============================================================================
# Amenities Decomposition Analysis (Principal Component Analysis)
#==============================================================================

cat("\n===============================================================================\n")
cat("AMENITIES DECOMPOSITION ANALYSIS (PCA)\n")
cat("===============================================================================\n\n")

amenities = df[, c("nschools","ndoctors","ncrime","nmuseums","nsports")]
pca <- prcomp(amenities, scale. = FALSE)
df$pc1 <- pca$x[,1]
df$pc2 <- pca$x[,2]

cat("PCA Summary:\n")
print(summary(pca))

cat("\n")

cat("PC1 (Highest Proportion of Variance) Loadings:\n")
print(round(pca$rotation[,1], 3))
cat("\n")

cat("Regression: PC1 ~ Log(Density):\n")
reg_pc1 <- lm(pc1 ~ logden, data=df)
cat("Number of observations:", nobs(reg_pc1), "\n\n")
print(summary(reg_pc1))
cat("\n")

pca_amenities_on_logden <- ggplot(df, aes(x = logden)) +
  geom_point(shape = 21, aes(y = pc1, fill = "PC1 (Amenities)"), alpha = 0.6) +
  geom_smooth(aes(y = pc1),  method = "lm", se = FALSE, color = "orange") +
  theme_light() +
  labs(
    y = "PC1 (First Principal Component)",
    x = "Log of Population Density",
    color = NULL,
    fill= NULL
  ) +
  scale_fill_manual(values = c("PC1 (Amenities)"   = "darkgreen"))

pca_amenities_on_rent <- ggplot(df, aes(x = rent_50sqm, y = pc1)) +
  geom_point(color = "purple", alpha = 0.6) +
  geom_smooth(method = "lm", formula = y~log(x-450), color = "darkcyan") +
  theme_light() +
  labs(
    y = "PC1 (First Principal Component)",
    x = "Monthly Rent (50sqm)"
  ) +
  scale_x_continuous(labels = scales::label_dollar(prefix = "€"))

pca_amenities_on_salary <- ggplot(df, aes(x = salary_2023)) +
  geom_point(shape = 21, aes(y = pc1, fill = "PC1 (Amenities)"), alpha = 0.6) +
  geom_smooth(aes(y = pc1),  method = "lm", formula = y~log(x-2000), se = FALSE, color = "pink") +
  theme_light() +
  labs(
    y = "PC1 (First Principal Component)",
    x = "Nominal Salary",
    color = NULL,
    fill= NULL
  ) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(labels = scales::label_dollar(prefix = "€")) +
  scale_fill_manual(values = c("PC1 (Amenities)"   = "darkgreen"))

pca_amenities_on_logden
ggsave("output/pca_amenities_on_logden.png", pca_amenities_on_logden, width = 8, height = 6, dpi = 300)
pca_amenities_on_rent
ggsave("output/pca_amenities_on_rent.png", pca_amenities_on_rent, width = 8, height = 6, dpi = 300)
pca_amenities_on_salary
ggsave("output/pca_amenities_on_salary.png", pca_amenities_on_salary, width = 8, height = 6, dpi = 300)

cat("Regression: PC1 ~ Rent (50sqm):\n")
regpcarent = lm(pc1 ~ I(log(rent_50sqm-450)), data = df)
cat("Number of observations:", nobs(regpcarent), "\n\n")
print(summary(regpcarent))
cat("\n")

cat("Regression: PC1 ~ Salary:\n")
regpcasalary = lm(pc1 ~ I(log(salary_2023-2000)), data = df)
cat("Number of observations:", nobs(regpcasalary), "\n\n")
print(summary(regpcasalary))
cat("\n")

#==============================================================================
# Heteroskedasticity Diagnostics
#==============================================================================

cat("\n===============================================================================\n")
cat("HETEROSKEDASTICITY DIAGNOSTICS\n")
cat("===============================================================================\n\n")

# Breusch-Pagan Tests
cat("BREUSCH-PAGAN TESTS FOR HETEROSKEDASTICITY:\n")
cat("---------------------------------------------\n\n")

cat("1. Salary ~ Log(Density):\n")
print(bptest(regsalary))
cat("\n")

cat("2. Rent (50sqm) ~ Log(Density):\n")
print(bptest(reghousing))
cat("\n")

cat("3. Disposable Income ~ Log(Density):\n")
print(bptest(regdisp))
cat("\n")

cat("4. Amenities ~ Log(Density):\n")
print(bptest(regamenities))
cat("\n")

cat("5. PC1 ~ Log(Density):\n")
print(bptest(reg_pc1))
cat("\n")

cat("6. PC1 ~ Rent (50sqm):\n")
print(bptest(regpcarent))
cat("\n")

cat("7. PC1 ~ Salary:\n")
print(bptest(regpcasalary))
cat("\n\n")

# Robust Standard Errors
cat("ROBUST STANDARD ERRORS (HC3):\n")
cat("---------------------------------------------\n\n")

cat("1. Salary ~ Log(Density):\n")
print(coeftest(regsalary, vcov = vcovHC(regsalary, type = "HC3")))
cat("\n")

cat("2. Rent (50sqm) ~ Log(Density):\n")
print(coeftest(reghousing, vcov = vcovHC(reghousing, type = "HC3")))
cat("\n")

cat("3. Disposable Income ~ Log(Density):\n")
print(coeftest(regdisp, vcov = vcovHC(regdisp, type = "HC3")))
cat("\n")

cat("4. Amenities ~ Log(Density):\n")
print(coeftest(regamenities, vcov = vcovHC(regamenities, type = "HC3")))
cat("\n")

cat("5. PC1 ~ Log(Density):\n")
print(coeftest(reg_pc1, vcov = vcovHC(reg_pc1, type = "HC3")))
cat("\n")

cat("6. PC1 ~ Rent (50sqm):\n")
print(coeftest(regpcarent, vcov = vcovHC(regpcarent, type = "HC3")))
cat("\n")

cat("7. PC1 ~ Salary:\n")
print(coeftest(regpcasalary, vcov = vcovHC(regpcasalary, type = "HC3")))
cat("\n\n")

# Residual Plots
cat("Generating residual plots...\n\n")

residuals_salary <- ggplot(data = NULL, aes(x = fitted(regsalary), y = resid(regsalary))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: Salary ~ Log(Density)", x = "Fitted Values", y = "Residuals")

residuals_housing <- ggplot(data = NULL, aes(x = fitted(reghousing), y = resid(reghousing))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: Rent ~ Log(Density)", x = "Fitted Values", y = "Residuals")

residuals_disp <- ggplot(data = NULL, aes(x = fitted(regdisp), y = resid(regdisp))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: Disposable Income ~ Log(Density)", x = "Fitted Values", y = "Residuals")

residuals_amenities <- ggplot(data = NULL, aes(x = fitted(regamenities), y = resid(regamenities))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: Amenities ~ Log(Density)", x = "Fitted Values", y = "Residuals")

residuals_pc1 <- ggplot(data = NULL, aes(x = fitted(reg_pc1), y = resid(reg_pc1))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: PC1 ~ Log(Density)", x = "Fitted Values", y = "Residuals")

residuals_pcarent <- ggplot(data = NULL, aes(x = fitted(regpcarent), y = resid(regpcarent))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: PC1 ~ Rent", x = "Fitted Values", y = "Residuals")

residuals_pcasalary <- ggplot(data = NULL, aes(x = fitted(regpcasalary), y = resid(regpcasalary))) +
  geom_point(alpha = 0.6, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "orange") +
  theme_light() +
  labs(title = "Residuals: PC1 ~ Salary", x = "Fitted Values", y = "Residuals")

residuals_salary
ggsave("output/residuals_salary.png", residuals_salary, width = 8, height = 6, dpi = 300)
residuals_housing
ggsave("output/residuals_housing.png", residuals_housing, width = 8, height = 6, dpi = 300)
residuals_disp
ggsave("output/residuals_disp.png", residuals_disp, width = 8, height = 6, dpi = 300)
residuals_amenities
ggsave("output/residuals_amenities.png", residuals_amenities, width = 8, height = 6, dpi = 300)
residuals_pc1
ggsave("output/residuals_pc1.png", residuals_pc1, width = 8, height = 6, dpi = 300)
residuals_pcarent
ggsave("output/residuals_pcarent.png", residuals_pcarent, width = 8, height = 6, dpi = 300)
residuals_pcasalary
ggsave("output/residuals_pcasalary.png", residuals_pcasalary, width = 8, height = 6, dpi = 300)

cat("Residual plots saved to output/ directory\n")

# Close output file
sink()
cat("Analysis complete. Output saved to output/output.txt\n")
cat("Graphs saved to output/ directory\n")

