# ============================================================
# Model F2-LD-F1: Mean Coverage (MC)
# ============================================================
# 1. Install packages
# options(repos = c(CRAN = "https://cloud.r-project.org"))
# install.packages(c("haven", "nparLD", "tidyr", "dplyr"), dependencies = TRUE)
# 2. Load packages
library(haven)
library(nparLD)
library(tidyr)
library(dplyr)
# 3. Check package version 2.3.4 or higher
packageVersion("nparLD")
# 4. Import SPSS data
datos <- read_sav(
  "C:/Users/José Moral/Documents/Estadística básica/Cuantiles/Simulation.sav")
# 5. Check imported data
str(datos)
head(datos)
names(datos)
# 6. Convert data from wide to long format
datos_long <- datos %>%
  pivot_longer(cols = c(Asymptotic_MC, Binomial_MC, Wilson_MC,
Boot_n_MC, Boot_m_MC), names_to = "Method", values_to = "Mean_coverage")
# 7. Define factors
datos_long$ID <- factor(datos_long$ID)
datos_long$Dist <- factor(datos_long$Dist)
datos_long$p_order <- factor(datos_long$p_order)
datos_long$n <- factor(datos_long$n)
datos_long$Method <- factor(
  datos_long$Method,
  levels = c("Asymptotic_MC", "Binomial_MC", "Wilson_MC",
             "Boot_n_MC", "Boot_m_MC")
)
# 8. Check data structure
str(datos_long)
head(datos_long)
# 9. Check number of observations
nrow(datos_long)
# 10. Check repeated measures
table(datos_long$Method)
# 11. Fit nonparametric mixed factorial model F2-LD-F1
# Model1 F2-LD-F1. Distribution x Quantile order x Method
# modelo <- nparLD(Mean_coverage ~ Dist * p_order * Method, data = datos_long, subject = "ID")
# Model2 F2-LD-F1. Distribution x Sample size x Method
modelo <- nparLD(Mean_coverage ~ Dist * n * Method, data = datos_long, subject = "ID")
# Model3 F2-LD-F1. Sample size x Quantile order x Method
# modelo <- nparLD(Mean_coverage ~ n * p_order * Method, data = datos_long, subject = "ID")
# ANOVA-type statistics
modelo$ATS
# 12. Display results
# summary(modelo)
# 13. ANOVA-type statistics
modelo$ATS
# 14. Relative treatment effects
RTE <- modelo$effects
# 14.1. Mean RTE by method
RTE %>%
  group_by(Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop")
# 14.2. Mean RTE by distribution and method
RTE %>%
#  group_by(Dist, Method) %>%
group_by(Dist, Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
  print(n = 25)
# 14.3. Mean RTE by quantile order and method
RTE %>%
  group_by(n, Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
  print(n = 30)


# ============================================================
# Model F2-LD-F1: Absolute Coverage Error (ACE)
# ============================================================
# 1. Load packages
library(haven)
library(nparLD)
library(tidyr)
library(dplyr)
# 2. Check package version 2.3.4 or higher
packageVersion("nparLD")
# 3. Import SPSS data
datos <- read_sav(
  "C:/Users/José Moral/Documents/Estadística básica/Cuantiles/Simulation.sav")
# 4. Check imported data
str(datos)
head(datos)
names(datos)
# 5. Convert data from wide to long format
datos_long <- datos %>%
  pivot_longer(cols = c(Asymptotic_ACE, Binomial_ACE, Wilson_ACE,
Boot_n_ACE, Boot_m_ACE), names_to = "Method", values_to = "Mean_ACE")
# 6. Define factors
datos_long$ID <- factor(datos_long$ID)
datos_long$Dist <- factor(datos_long$Dist)
datos_long$p_order <- factor(datos_long$p_order)
datos_long$n <- factor(datos_long$n)
datos_long$Method <- factor(
  datos_long$Method,
  levels = c("Asymptotic_ACE", "Binomial_ACE", "Wilson_ACE",
             "Boot_n_ACE", "Boot_m_ACE")
)
# 7. Check data structure
str(datos_long)
head(datos_long)
# 8. Check number of observations
nrow(datos_long)
# 9. Check repeated measures
table(datos_long$Method)
# 10. Fit nonparametric mixed factorial model F2-LD-F1
# Model1 F2-LD-F1. Distribution x Quantile order x Method
# modelo <- nparLD(Mean_ACE ~ Dist * p_order * Method, data = datos_long, subject = "ID")
# Model2 F2-LD-F1. Distribution x Sample size x Method
# modelo <- nparLD(Mean_ACE ~ Dist * n * Method, data = datos_long, subject = "ID")
# Model3 F2-LD-F1. Sample size x Quantile order x Method
modelo <- nparLD(Mean_ACE ~ n * p_order * Method, data = datos_long, subject = "ID")
# 11. ANOVA-type statistics
modelo$ATS
# 12. Display results
# summary(modelo)
# 13. ANOVA-type statistics
modelo$ATS
# 14. Relative treatment effects
RTE <- modelo$effects
# 14.1. Mean RTE by method
RTE %>%
  group_by(Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop")
# 14.2. Mean RTE by distribution and method
RTE %>%
#  group_by(Dist, Method) %>%
group_by(Dist, Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
  print(n = 25)
# 14.3. Mean RTE by quantile order and method
RTE %>%
  group_by(p_order, Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
  print(n = 25)
# 14.3. Mean RTE by quantile order and method
RTE %>%
  group_by(n, Method) %>%
  summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
  print(n = 30)
# ============================================================
# Model F2-LD-F1: Mean Confidence Interval Width (MCIW)
# ============================================================
# ============================================================
# NONPARAMETRIC MIXED FACTORIAL ANALYSIS (F2-LD-F1)
# Dependent variable: Mean Confidence Interval Width (MCIW)
# ============================================================
# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------
library(haven)
library(nparLD)
library(tidyr)
library(dplyr)
packageVersion("nparLD")
# ------------------------------------------------------------
# 2. Import SPSS data
# ------------------------------------------------------------
datos <- read_sav(
  "C:/Users/José Moral/Documents/Estadística básica/Cuantiles/Simulation.sav"
)
# Check imported data
str(datos)
head(datos)
names(datos)
# ------------------------------------------------------------
# 3. Convert data from wide to long format
# ------------------------------------------------------------
datos_long <- datos %>%
  pivot_longer(
    cols = c(
      Asymptotic_MCIW,
      Binomial_MCIW,
      Wilson_MCIW,
      Boot_n_MCIW,
      Boot_m_MCIW
    ),
    names_to = "Method",
    values_to = "MCIW",
    values_drop_na = FALSE
  )
# ------------------------------------------------------------
# 4. Define factors
# ------------------------------------------------------------
datos_long <- datos_long %>%
  mutate(
    ID = factor(ID),
    Dist = factor(Dist),
    p_order = factor(p_order),
    n = factor(n),
    Method = factor(
      Method,
      levels = c(
        "Asymptotic_MCIW",
        "Binomial_MCIW",
        "Wilson_MCIW",
        "Boot_n_MCIW",
        "Boot_m_MCIW"
      )
    )
  )
# ------------------------------------------------------------
# 5. Check data structure
# ------------------------------------------------------------
str(datos_long)
head(datos_long)
cat("\nTotal observations:\n")
print(nrow(datos_long))
cat("\nObservations by method:\n")
print(table(datos_long$Method))
# ------------------------------------------------------------
# 6. Check missing values
# ------------------------------------------------------------
cat("\nMissing values by method:\n")
missing_method <- datos_long %>%
  group_by(Method) %>%
  summarise(
    Total = n(),
    Missing = sum(is.na(MCIW)),
    Valid = sum(!is.na(MCIW)),
    .groups = "drop"
  )
print(missing_method, n = Inf)
# ------------------------------------------------------------
# 7. Identify experimental conditions with missing values
# ------------------------------------------------------------
cat("\nExperimental conditions with missing MCIW:\n")
missing_conditions <- datos_long %>%
  filter(is.na(MCIW)) %>%
  select(ID, Dist, p_order, n, Method)
print(missing_conditions, n = Inf)
# ------------------------------------------------------------
# 8. Identify complete experimental conditions
# ------------------------------------------------------------
complete_ID <- datos_long %>%
  group_by(ID) %>%
  summarise(
    Complete = n() == 5 && all(!is.na(MCIW)),
    .groups = "drop"
  ) %>%
  filter(Complete) %>%
  pull(ID)
# ------------------------------------------------------------
# 9. Retain complete experimental conditions
# ------------------------------------------------------------
datos_analisis <- datos_long %>%
  filter(ID %in% complete_ID) %>%
  droplevels()
cat("\nOriginal experimental conditions:\n")
print(n_distinct(datos_long$ID))
cat("\nComplete experimental conditions:\n")
print(n_distinct(datos_analisis$ID))
cat("\nExcluded experimental conditions:\n")
print(
  n_distinct(datos_long$ID) -
    n_distinct(datos_analisis$ID)
)
cat("\nObservations by method after filtering:\n")
print(table(datos_analisis$Method))
# ------------------------------------------------------------
# 10. Check observations per experimental group
# ------------------------------------------------------------
cat("\nModel 1: Distribution x Quantile order\n")
groups_model1 <- datos_analisis %>%
  distinct(ID, Dist, p_order) %>%
  count(Dist, p_order, name = "N")
print(groups_model1, n = Inf)
cat("\nModel 2: Distribution x Sample size\n")
groups_model2 <- datos_analisis %>%
  distinct(ID, Dist, n) %>%
  count(Dist, n, name = "N")
print(groups_model2, n = Inf)
# ------------------------------------------------------------
# 11. Check missing combinations of factors
# ------------------------------------------------------------
check_cells <- function(data, factor1, factor2) {
  data %>%
    count(
      {{ factor1 }},
      {{ factor2 }},
      name = "N"
    ) %>%
    complete(
      {{ factor1 }},
      {{ factor2 }},
      fill = list(N = 0)
    ) %>%
    filter(N == 0)
}
# Model 1: Distribution x Quantile order
cat("\nEmpty cells: Model 1\n")
print(
  check_cells(datos_analisis, Dist, p_order),
  n = Inf
)
# Model 2: Distribution x Sample size
cat("\nEmpty cells: Model 2\n")
print(
  check_cells(datos_analisis, Dist, n),
  n = Inf
)
# ------------------------------------------------------------
# 12. Fit F2-LD-F1 models
# ------------------------------------------------------------
# Model 1: Distribution x Quantile order x Method
modelo1 <- nparLD(
  MCIW ~ Dist * p_order * Method,
  data = datos_analisis,
  subject = "ID"
)
# Model 2: Distribution x Sample size x Method
modelo2 <- nparLD(
  MCIW ~ Dist * n * Method,
  data = datos_analisis,
  subject = "ID"
)
# ------------------------------------------------------------
# 13. ANOVA-type statistics (ATS)
# ------------------------------------------------------------
cat("\n====================================\n")
cat("MODEL 1: Distribution x Quantile\n")
cat("====================================\n")
print(modelo1$ATS)
cat("\n====================================\n")
cat("MODEL 2: Distribution x Sample size\n")
cat("====================================\n")
print(modelo2$ATS)
# ------------------------------------------------------------
# 14. Extract relative treatment effects (RTE)
# ------------------------------------------------------------
RTE1 <- modelo1$effects
RTE2 <- modelo2$effects
# ------------------------------------------------------------
# 15. Mean RTE by method
# ------------------------------------------------------------
cat("\nMean RTE by method:\n")
RTE_method <- RTE1 %>%
  group_by(Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  )
print(RTE_method, n = Inf)
# ------------------------------------------------------------
# 16. Mean RTE by distribution and method
# ------------------------------------------------------------
cat("\nMean RTE by distribution and method:\n")
RTE_dist_method <- RTE1 %>%
  group_by(Dist, Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  )
print(RTE_dist_method, n = Inf)
# ------------------------------------------------------------
# 17. Mean RTE by quantile order and method
# ------------------------------------------------------------
cat("\nMean RTE by quantile order and method:\n")
RTE_quantile_method <- RTE1 %>%
  group_by(p_order, Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  )
print(RTE_quantile_method, n = Inf)
# ------------------------------------------------------------
# 18. Mean RTE by sample size and method
# ------------------------------------------------------------
cat("\nMean RTE by sample size and method:\n")
RTE_n_method <- RTE2 %>%
  group_by(n, Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  )
print(RTE_n_method, n = Inf)
# ------------------------------------------------------------
# 19. Check agreement of common RTE estimates
# ------------------------------------------------------------
cat("\nCompare mean RTE by method across models:\n")
compare_method <- bind_rows(
  RTE1 %>%
    group_by(Method) %>%
    summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
    mutate(Model = "Model 1"),
  RTE2 %>%
    group_by(Method) %>%
    summarise(RTE_mean = mean(RTE), .groups = "drop") %>%
    mutate(Model = "Model 2")
)
print(compare_method, n = Inf)
# ------------------------------------------------------------
# 20. Final summary
# ------------------------------------------------------------
cat("\n====================================\n")
cat("ANALYSIS COMPLETED\n")
cat("====================================\n")
cat("\nOriginal conditions:",
    n_distinct(datos_long$ID))
cat("\nComplete conditions:",
    n_distinct(datos_analisis$ID))
cat("\nExcluded conditions:",
    n_distinct(datos_long$ID) -
      n_distinct(datos_analisis$ID))
cat("\n")
# ============================================================
# MODEL 3: Sample size x Quantile order x Method
# Complete conditions with n >= 100
# ============================================================
library(dplyr)
library(nparLD)
# 1. Select sample sizes >= 100
datos_modelo3 <- datos_analisis %>%
  filter(as.numeric(as.character(n)) >= 100) %>%
  droplevels()
# 2. Check experimental conditions
cat("\nNumber of experimental conditions:\n")
print(n_distinct(datos_modelo3$ID))
# 3. Check observations per group
datos_modelo3 %>%
  distinct(ID, n, p_order) %>%
  count(n, p_order, name = "N") %>%
  print(n = Inf)
# 4. Fit F2-LD-F1 model
modelo3 <- nparLD(
  MCIW ~ n * p_order * Method,
  data = datos_modelo3,
  subject = "ID"
)
# 5. ANOVA-type statistics
print(modelo3$ATS)
# 6. Relative treatment effects
RTE3 <- modelo3$effects
# Mean RTE by method
RTE3 %>%
  group_by(Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  ) %>%
  print(n = Inf)
# Mean RTE by sample size and method
RTE3 %>%
  group_by(n, Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  ) %>%
  print(n = Inf)
# Mean RTE by quantile order and method
RTE3 %>%
  group_by(p_order, Method) %>%
  summarise(
    RTE_mean = mean(RTE),
    .groups = "drop"
  ) %>%
  print(n = Inf)


# ============================================================
# Mean diagrams for ACE (Figures 1-5)
# ============================================================
# 1. Libraries
library(haven)
library(ggplot2)
library(dplyr)
library(tidyr)
# 2. Import data
datos <- read_sav(
"C:/Users/José Moral/Documents/Estadística básica/Cuantiles/Simulation.sav"
)
# 3. Distribution names
distribution_names <- c(
  "Cauchy",
  "Exponential",
  "Poisson",
  "Discrete uniform",
  "Beta-binomial"
)
# 4. Reshape data to long format
datos_long <- datos %>%
  pivot_longer(
    cols = c(
      Asymptotic_ACE,
      Binomial_ACE,
      Wilson_ACE,
      Boot_n_ACE,
      Boot_m_ACE
    ),
    names_to = "Method",
    values_to = "ACE"
  ) %>%
  mutate(
    Method = factor(
      Method,
      levels = c(
        "Asymptotic_ACE",
        "Binomial_ACE",
        "Wilson_ACE",
        "Boot_n_ACE",
        "Boot_m_ACE"
      ),
      labels = c(
        "Asymptotic",
        "Binomial",
        "Wilson",
        "Bootstrap n-out-of-n",
        "Bootstrap m-out-of-n"
      )
    ),
    p_order = factor(
      p_order,
      levels = c(0.05, 0.25, 0.50, 0.75, 0.95),
      labels = c(
        "p_order = 0.05",
        "p_order = 0.25",
        "p_order = 0.50",
        "p_order = 0.75",
        "p_order = 0.95"
      )
    ),
    n = factor(
      n,
      levels = c(20, 50, 100, 250, 500, 1000)
    )
  )
# 5. Colors for the five methods
method_colors <- c(
  "Asymptotic" = "#4472C4",
  "Binomial" = "#C00000",
  "Wilson" = "#00A6A6",
  "Bootstrap n-out-of-n" = "#8064A2",
  "Bootstrap m-out-of-n" = "#548235"
)
# 6. Output directory
output_dir <- "C:/Users/José Moral/Documents/Estadística básica/Cuantiles"
# 7. Generate and save the five figures
for (d in 1:5) {
  datos_dist <- datos_long %>%
    filter(Dist == d)
  figura <- ggplot(
    datos_dist,
    aes(
      x = n,
      y = ACE,
      color = Method,
      group = Method
    )
  ) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(
      ~ p_order,
      ncol = 3
    ) +
    scale_color_manual(
      values = method_colors
    ) +
    scale_y_continuous(
      limits = c(0, 0.70),
      breaks = seq(0, 0.70, 0.10),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      title = paste(
        "Absolute coverage error:",
        distribution_names[d],
        "distribution"
      ),
      x = "Sample size (n)",
      y = "Absolute coverage error (ACE)",
      color = "Method"
    ) +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 14
      ),
      strip.text = element_text(
        face = "bold",
        size = 11
      ),
      legend.position = "bottom",
      legend.title = element_text(
        face = "bold"
      ),
      panel.grid.minor = element_blank()
    )
  # Save figure as JPG
  ggsave(
    filename = file.path(
      output_dir,
      paste0(
        "ACE_",
        gsub(" ", "_", distribution_names[d]),
        ".jpg"
      )
    ),
    plot = figura,
    width = 12,
    height = 8,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}


# ============================================================
# Mean diagrams for MCIW (Figures 6-10)
# ============================================================
# 1. Libraries
library(haven)
library(ggplot2)
library(dplyr)
library(tidyr)
# 2. Import data
datos <- read_sav(
  "C:/Users/José Moral/Documents/Estadística básica/Cuantiles/Simulation.sav"
)
# 3. Distribution names
distribution_names <- c(
  "Cauchy",
  "Exponential",
  "Poisson",
  "Discrete uniform",
  "Beta-binomial"
)
# 4. Reshape data to long format
datos_long <- datos %>%
  pivot_longer(
    cols = c(
      Asymptotic_MCIW,
      Binomial_MCIW,
      Wilson_MCIW,
      Boot_n_MCIW,
      Boot_m_MCIW
    ),
    names_to = "Method",
    values_to = "MCIW"
  ) %>%
  mutate(
    Method = factor(
      Method,
      levels = c(
        "Asymptotic_MCIW",
        "Binomial_MCIW",
        "Wilson_MCIW",
        "Boot_n_MCIW",
        "Boot_m_MCIW"
      ),
      labels = c(
        "Asymptotic",
        "Binomial",
        "Wilson",
        "Bootstrap n-out-of-n",
        "Bootstrap m-out-of-n"
      )
    ),
    p_order = factor(
      p_order,
      levels = c(0.05, 0.25, 0.50, 0.75, 0.95),
      labels = c(
        "p_order = 0.05",
        "p_order = 0.25",
        "p_order = 0.50",
        "p_order = 0.75",
        "p_order = 0.95"
      )
    ),
    n = factor(
      n,
      levels = c(20, 50, 100, 250, 500, 1000)
    )
  )
# 5. Colors for the five methods
method_colors <- c(
  "Asymptotic" = "#4472C4",
  "Binomial" = "#C00000",
  "Wilson" = "#00A6A6",
  "Bootstrap n-out-of-n" = "#8064A2",
  "Bootstrap m-out-of-n" = "#548235"
)
# 6. Output directory
output_dir <- "C:/Users/José Moral/Documents/Estadística básica/Cuantiles"
# 7. Generate and save the five figures
for (d in 1:5) {
datos_dist <- datos_long %>%
  filter(
    Dist == d,
    !is.na(MCIW),
    is.finite(MCIW)
  )
  figura <- ggplot(
    datos_dist,
    aes(
      x = n,
      y = MCIW,
      color = Method,
      group = Method
    )
  ) +
geom_line(
  aes(group = interaction(Method, cumsum(is.na(MCIW)))),
  linewidth = 0.8,
  na.rm = TRUE
) +
geom_point(
  size = 1.8,
  na.rm = TRUE
) +
facet_wrap(
  ~ p_order,
  ncol = 3,
  scales = "free_y"
) +
    scale_color_manual(
      values = method_colors
    ) +
    scale_y_continuous(
      limits = c(0, NA),
      expand = expansion(mult = c(0, 0.05))
    ) +
    labs(
      title = paste(
        "Mean confidence interval width:",
        distribution_names[d],
        "distribution"
      ),
      x = "Sample size (n)",
      y = "Mean confidence interval width (MCIW)",
      color = "Method"
    ) +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 14
      ),
      strip.text = element_text(
        face = "bold",
        size = 11
      ),
      legend.position = "bottom",
      legend.title = element_text(
        face = "bold"
      ),
      panel.grid.minor = element_blank()
    )
  # Save figure as JPG
  ggsave(
    filename = file.path(
      output_dir,
      paste0(
        "MCIW_",
        gsub(" ", "_", distribution_names[d]),
        ".jpg"
      )
    ),
    plot = figura,
    width = 12,
    height = 8,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}
