# ============================================================
# COMPLETE SURVIVAL ANALYSIS FOR FOOD PANTRY DATA 
# ============================================================

# Libraries
required_packages <- c("readxl", "survival", "survminer", "dplyr", "tidyr", 
                       "ggplot2", "lubridate", "viridis", "RColorBrewer", 
                       "gridExtra", "corrplot", "broom", "fmsb")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}
library(readxl)
library(survival)
library(survminer)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(viridis)        # For color scales
library(RColorBrewer)   # For additional color palettes
library(gridExtra)      # For arranging multiple plots
library(corrplot)       # For correlation matrix
library(broom)          # For tidying model outputs
library(fmsb)           # For radar charts

# ============================================================
# sheets
# ============================================================

file_path <- "/Users/lonaogbara/Downloads/Grab and Go Food Pantry 2025 - CAPSTONE REDACTED.xlsx"

sheet_names <- excel_sheets(file_path)
monthly_sheets <- sheet_names[grepl("2025$", sheet_names)]
print(paste("Found", length(monthly_sheets), "monthly sheets:"))

dfinit <- data.frame()
for (sheet in monthly_sheets) {
  print(paste("Reading sheet:", sheet))
  temp_df <- read_excel(file_path, sheet = sheet)
  temp_df$month_sheet <- sheet
  temp_df <- temp_df %>% mutate(across(everything(), as.character))
  dfinit <- bind_rows(dfinit, temp_df)
}

names(dfinit) <- make.names(names(dfinit))

# ============================================================
# id
# ============================================================

dfinit$time <- ymd_hms(dfinit$Timestamp)

dfinit <- dfinit %>%
  mutate(
    id_fix = coalesce(as.character(Client.ID), as.character(CLIENT.ID))
  ) %>%
  filter(!is.na(time))

# ============================================================
# age
# ============================================================

dfinit <- dfinit %>%
  mutate(
    age_type = case_when(
      What.age.group.does.the.client.belong.to..Head.of.Household. %in% 
        c("18 - 24 Years", "18 - 34 Years") ~ "Young Adult",
      What.age.group.does.the.client.belong.to..Head.of.Household. %in% 
        c("25 - 44 Years", "35 - 59 Years", "45- 54 Years", "55 -59 Years") ~ "Middle Adult",
      What.age.group.does.the.client.belong.to..Head.of.Household. %in% 
        c("60 - 64 Years", "60 - 69 Years", "65 - 74 Years", "70 +", "75+ Years") ~ "Senior",
      TRUE ~ NA_character_
    )
  )

# ============================================================
# households
# ============================================================

dfinit <- dfinit %>%
  mutate(
    num_female = as.numeric(What.is.the.total...Females.in.the.Household),
    num_male = as.numeric(What.is.the.total...Males.in.the.Household.)
  )

dfinit$num_female[is.na(dfinit$num_female)] <- 0
dfinit$num_male[is.na(dfinit$num_male)] <- 0

# ============================================================
# 
# ============================================================

client_summary <- dfinit %>%
  group_by(id_fix) %>%
  summarise(
    first_visit = min(time, na.rm = TRUE),
    last_visit = max(time, na.rm = TRUE),
    age_type = first(na.omit(age_type)),
    num_female = first(num_female),
    num_male = first(num_male),
    total_visits = n(),
    # Get income value for each client
    income_value = first(na.omit(What.is.the.total.Monthly..Household.Income...Combined.Gross.Monthly.For.all.Income.Types.and.Members.with.Income.))
  ) %>%
  filter(!is.na(first_visit), !is.na(last_visit)) %>%
  mutate(
    time_months = as.numeric(difftime(last_visit, first_visit, units = "days")) / 30,
    uncensored = !(month(last_visit) == 12)
  )

# ============================================================
# income groups
# ============================================================
client_summary <- client_summary %>%
  mutate(
    income_num = as.numeric(gsub("[^0-9.]", "", income_value))
  )
valid_incomes <- client_summary$income_num[!is.na(client_summary$income_num) & client_summary$income_num < 100000]
income_breaks <- quantile(valid_incomes, probs = c(0, 1/3, 2/3, 1), na.rm = TRUE)
print("Income tertile breaks:")
print(income_breaks)

# assign income groups
client_summary <- client_summary %>%
  mutate(
    income_type = case_when(
      is.na(income_num) ~ NA_character_,
      income_num <= income_breaks[2] ~ "Low",
      income_num <= income_breaks[3] ~ "Medium",
      TRUE ~ "High"
    )
  )

print(paste("Total clients:", nrow(client_summary)))
print("Age distribution:")
print(table(client_summary$age_type, useNA = "ifany"))
print("Income distribution:")
print(table(client_summary$income_type, useNA = "ifany"))
print("Censoring summary:")
print(table(client_summary$uncensored))

# ============================================================
# overall survival curve
# ============================================================

surv_obj <- Surv(time = client_summary$time_months, event = client_summary$uncensored)
km_fit <- survfit(surv_obj ~ 1)

ggsurvplot(km_fit,
           data = client_summary,
           conf.int = TRUE,
           conf.int.fill = "blue",
           conf.int.alpha = 0.25,
           ylim = c(0, 0.6),
           xlab = "time (months) t",
           ylab = "est. probability of continued program use S(t)",
           title = "Probability of Continued Use of the Food Pantry Program",
           legend = "none",
           palette = "blue")

# ============================================================
# survival by income
# ============================================================

income_data <- client_summary[!is.na(client_summary$income_type), ]
income_data$income_type <- factor(income_data$income_type, levels = c("Low", "Medium", "High"))

print("Event counts by income level:")
print(table(income_data$income_type, income_data$uncensored))

km_income <- survfit(Surv(time_months, uncensored) ~ income_type, data = income_data)

ggsurvplot(km_income,
           data = income_data,
           conf.int = TRUE,
           conf.int.alpha = 0.25,
           ylim = c(0, 0.6),
           xlab = "time (months) t",
           ylab = "est. probability of continued program use S(t)",
           title = "Probability of Continued Use of the Food Pantry Program by Income Level",
           legend.title = "Income Level",
           legend.labs = c("< $1000", "$1000 - 3000", "> $3000"),
           palette = c("red", "orange", "blue"))

# ============================================================
# survival by age
# ============================================================

age_data <- client_summary[!is.na(client_summary$age_type), ]
age_data$age_type <- factor(age_data$age_type, levels = c("Young Adult", "Middle Adult", "Senior"))

km_age <- survfit(Surv(time_months, uncensored) ~ age_type, data = age_data)

ggsurvplot(km_age,
           data = age_data,
           conf.int = TRUE,
           conf.int.alpha = 0.25,
           ylim = c(0, 0.7),
           xlab = "time (months) t",
           ylab = "est. probability of continued program use S(t)",
           title = "Probability of Continued Use of the Food Pantry Program by Age Group",
           legend.title = "Age Group",
           legend.labs = c("Young Adult", "Middle Adult", "Senior"),
           palette = c("red", "orange", "blue"))

# ============================================================
# ppm
# ============================================================

dfinit$num_people <- dfinit$num_male + dfinit$num_female
dfinit$month <- as.numeric(format(dfinit$time, "%m"))

people_per_month <- dfinit %>%
  filter(!is.na(month)) %>%
  group_by(month) %>%
  summarise(People = sum(num_people, na.rm = TRUE)) %>%
  arrange(month)

cat("\n========================================\n")
cat("PEOPLE PER MONTH STATISTICS\n")
cat("========================================\n")
cat("Median people per month:", median(people_per_month$People, na.rm = TRUE), "\n")
cat("Standard deviation:", sd(people_per_month$People, na.rm = TRUE), "\n")
cat("Variance:", var(people_per_month$People, na.rm = TRUE), "\n\n")
print(people_per_month)

ggplot(people_per_month, aes(x = factor(month), y = People)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Estimated People Assisted per Month",
       x = "Month",
       y = "People") +
  theme_minimal()

# ============================================================
# summary
# ============================================================

cat("\n========================================\n")
cat("DATA SUMMARY\n")
cat("========================================\n")
cat("Total visits recorded:", nrow(dfinit), "\n")
cat("Total unique clients:", nrow(client_summary), "\n")
cat("\nAge distribution:\n")
print(table(client_summary$age_type, useNA = "ifany"))
cat("\nIncome distribution:\n")
print(table(client_summary$income_type, useNA = "ifany"))
cat("\nAverage visits per client:", round(mean(client_summary$total_visits), 2), "\n")
cat("Median visits per client:", median(client_summary$total_visits), "\n")
# ============================================================
# survival tests
# ============================================================
# Log-rank test for income groups
cat("\n--- Log-rank test: Income Groups ---\n")
income_diff <- survdiff(Surv(time_months, uncensored) ~ income_type, data = income_data)
print(income_diff)

# Log-rank test for age groups
cat("\n--- Log-rank test: Age Groups ---\n")
age_diff <- survdiff(Surv(time_months, uncensored) ~ age_type, data = age_data)
print(age_diff)
# ============================================================
# cox proportional hazards
# ============================================================
cox_data <- client_summary %>%
  filter(!is.na(age_type), !is.na(income_type)) %>%
  mutate(
    age_type = factor(age_type, levels = c("Young Adult", "Middle Adult", "Senior")),
    income_type = factor(income_type, levels = c("Low", "Medium", "High"))
  )

# cox model
cox_model <- coxph(Surv(time_months, uncensored) ~ age_type + income_type + num_female + num_male, 
                   data = cox_data)

cat("\n--- Cox Model Summary ---\n")
print(summary(cox_model))

cat("\n--- Hazard Ratios (exp(coef)) ---\n")
print(exp(coef(cox_model)))

# forest plot 
library(broom)
cox_tidy <- tidy(cox_model, exponentiate = TRUE, conf.int = TRUE)

ggplot(cox_tidy, aes(x = estimate, y = term)) +
  geom_point(size = 3, color = "steelblue") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "red") +
  labs(title = "Hazard Ratios from Cox Proportional Hazards Model",
       x = "Hazard Ratio (95% CI)",
       y = "Predictor") +
  theme_minimal()
# ============================================================
# seasonal patterns
# ============================================================
# visits by day of week
dfinit$day_of_week <- weekdays(dfinit$time)
day_counts <- dfinit %>%
  count(day_of_week, sort = TRUE)
cat("\n--- Visits by Day of Week ---\n")
print(day_counts)

ggplot(dfinit, aes(x = day_of_week)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Visits by Day of Week", x = "Day", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# visits by month
dfinit$visit_month <- format(dfinit$time, "%B")
dfinit$visit_month <- factor(dfinit$visit_month, levels = month.name)
month_counts <- dfinit %>%
  count(visit_month, sort = TRUE)
cat("\n--- Visits by Month ---\n")
print(month_counts)

ggplot(dfinit, aes(x = visit_month)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Visits by Month", x = "Month", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# ============================================================
# visit frquency analysis
# ==========================================================
cat("\n--- Visit Distribution Summary ---\n")
print(summary(client_summary$total_visits))
cat("\nStandard deviation of visits:", sd(client_summary$total_visits), "\n")

# distribution of visits per client
ggplot(client_summary, aes(x = total_visits)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Visits per Client",
       x = "Number of Visits",
       y = "Number of Clients") +
  theme_minimal()

# avg visits by age and income
cat("\n--- Average Visits by Age and Income ---\n")
visit_summary <- client_summary %>%
  group_by(age_type, income_type) %>%
  summarise(
    n = n(),
    avg_visits = round(mean(total_visits), 2),
    median_visits = median(total_visits),
    .groups = 'drop'
  ) %>%
  arrange(desc(avg_visits))
print(visit_summary)
# ============================================================
# zip codes
# ============================================================
zip_counts <- dfinit %>%
  count(Zipcode, sort = TRUE) %>%
  head(10)

cat("\n--- Top 10 Zip Codes by Visits ---\n")
print(zip_counts)

cat("\n--- Unique Zip Codes Served ---\n")
cat("Total unique zip codes:", length(unique(dfinit$Zipcode)), "\n")

ggplot(zip_counts, aes(x = reorder(Zipcode, n), y = n)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 Zip Codes by Visits",
       x = "Zip Code", y = "Number of Visits") +
  theme_minimal()
# ============================================================
# extra
# ============================================================
client_summary$household_size <- client_summary$num_female + client_summary$num_male
library(viridis)
library(RColorBrewer)
library(gridExtra)
library(corrplot)
library(broom)
library(fmsb)

# ============================================================
# cummulative events plot
# ============================================================

# overall cumulative hazard
ggsurvplot(km_fit,
           data = client_summary,
           fun = "cumhaz",
           conf.int = TRUE,
           palette = "blue",
           xlab = "time (months) t",
           ylab = "Cumulative Hazard H(t)",
           title = "Cumulative Hazard of Program Dropout")

# by age group
ggsurvplot(km_age,
           data = age_data,
           fun = "cumhaz",
           conf.int = TRUE,
           palette = c("red", "orange", "blue"),
           legend.title = "Age Group",
           legend.labs = c("Young Adult", "Middle Adult", "Senior"),
           xlab = "time (months) t",
           ylab = "Cumulative Hazard H(t)",
           title = "Cumulative Hazard by Age Group")

# by income group
ggsurvplot(km_income,
           data = income_data,
           fun = "cumhaz",
           conf.int = TRUE,
           palette = c("red", "orange", "blue"),
           legend.title = "Income Level",
           legend.labs = c("< $1000", "$1000 - 3000", "> $3000"),
           xlab = "time (months) t",
           ylab = "Cumulative Hazard H(t)",
           title = "Cumulative Hazard by Income Level")

# ============================================================
# heatmap
# ============================================================

dfinit$visit_month_num <- as.numeric(format(dfinit$time, "%m"))
dfinit$visit_day <- as.numeric(format(dfinit$time, "%d"))

heatmap_data <- dfinit %>%
  group_by(visit_month_num, visit_day) %>%
  summarise(visit_count = n(), .groups = 'drop') %>%
  filter(!is.na(visit_day), !is.na(visit_month_num))

ggplot(heatmap_data, aes(x = visit_day, y = factor(visit_month_num, 
                                                   labels = month.abb[unique(visit_month_num)]))) +
  geom_tile(aes(fill = visit_count), color = "white") +
  scale_fill_viridis_c(option = "plasma", name = "Visits") +
  labs(title = "Visit Frequency by Day and Month",
       x = "Day of Month",
       y = "Month") +
  theme_minimal() +
  theme(panel.grid = element_blank())

# ============================================================
# client retention flow
# ============================================================

visit_sequence <- dfinit %>%
  group_by(id_fix) %>%
  arrange(time) %>%
  mutate(visit_number = row_number()) %>%
  ungroup()

visit_retention <- visit_sequence %>%
  group_by(visit_number) %>%
  summarise(
    clients = n_distinct(id_fix),
    .groups = 'drop'
  ) %>%
  filter(visit_number <= 12)

ggplot(visit_retention, aes(x = visit_number, y = clients)) +
  geom_line(color = "steelblue", size = 1.5) +
  geom_point(color = "steelblue", size = 3) +
  geom_area(fill = "steelblue", alpha = 0.3) +
  labs(title = "Client Retention by Visit Number",
       x = "Visit Number",
       y = "Number of Clients") +
  scale_x_continuous(breaks = 1:12) +
  theme_minimal()

# ============================================================
# demo bar chart
# ============================================================
# demographic summary
demographic_summary <- client_summary %>%
  filter(!is.na(age_type)) %>%
  group_by(age_type) %>%
  summarise(
    avg_visits = mean(total_visits, na.rm = TRUE),
    avg_household = mean(household_size, na.rm = TRUE),
    retention_rate = mean(!uncensored, na.rm = TRUE) * 100,
    n_clients = n(),
    .groups = 'drop'
  )

cat("\n--- Demographic Summary by Age Group ---\n")
print(demographic_summary)

# bar chart comparison
demographic_long <- demographic_summary %>%
  pivot_longer(cols = c(avg_visits, avg_household, retention_rate),
               names_to = "metric",
               values_to = "value")

ggplot(demographic_long, aes(x = age_type, y = value, fill = age_type)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ metric, scales = "free_y") +
  scale_fill_manual(values = c("Young Adult" = "red", 
                               "Middle Adult" = "orange", 
                               "Senior" = "blue")) +
  labs(title = "Demographic Comparison by Age Group",
       x = "Age Group",
       y = "Value") +
  theme_minimal() +
  theme(legend.position = "none")

# ============================================================
# 
# ============================================================

p1 <- ggplot(age_data, aes(x = age_type, y = time_months, fill = age_type)) +
  geom_violin(alpha = 0.7, trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", alpha = 0.5) +
  scale_fill_manual(values = c("red", "orange", "blue")) +
  labs(title = "Program Duration by Age",
       x = "Age Group",
       y = "Time (months)") +
  theme_minimal() +
  theme(legend.position = "none")

p2 <- ggplot(income_data, aes(x = income_type, y = time_months, fill = income_type)) +
  geom_violin(alpha = 0.7, trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", alpha = 0.5) +
  scale_fill_manual(values = c("red", "orange", "blue")) +
  labs(title = "Program Duration by Income",
       x = "Income Level",
       y = "Time (months)") +
  theme_minimal() +
  theme(legend.position = "none")

grid.arrange(p1, p2, ncol = 2)

# ============================================================
# donut chart
# ============================================================

censoring_data <- client_summary %>%
  count(uncensored) %>%
  mutate(
    pct = n / sum(n) * 100,
    label = ifelse(uncensored, "Dropped Out", "Still Active"),
    ymax = cumsum(pct) / 100,
    ymin = lag(ymax, default = 0),
    label_pos = (ymax + ymin) / 2
  )

ggplot(censoring_data, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = label)) +
  geom_rect() +
  geom_text(aes(x = 3.5, y = label_pos, label = paste0(round(pct, 1), "%")), 
            size = 5, color = "white") +
  coord_polar(theta = "y") +
  xlim(c(2, 4)) +
  scale_fill_manual(values = c("Dropped Out" = "#E74C3C", "Still Active" = "#2ECC71")) +
  labs(title = "Program Retention Status") +
  theme_void() +
  theme(legend.title = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 16))

# ============================================================
# bubble chart
# ============================================================

bubble_data <- client_summary %>%
  filter(!is.na(age_type), !is.na(income_type)) %>%
  group_by(age_type, income_type) %>%
  summarise(
    n_clients = n(),
    avg_visits = mean(total_visits, na.rm = TRUE),
    .groups = 'drop'
  )

ggplot(bubble_data, aes(x = age_type, y = income_type, size = n_clients, color = avg_visits)) +
  geom_point(alpha = 0.7) +
  scale_size_continuous(range = c(5, 20), name = "Number of Clients") +
  scale_color_viridis_c(name = "Avg Visits") +
  labs(title = "Client Demographics and Visit Patterns",
       x = "Age Group",
       y = "Income Level") +
  theme_minimal()

# ============================================================
# correlation heatmap
# ============================================================

cor_data <- client_summary %>%
  select(time_months, total_visits, household_size, num_female, num_male) %>%
  na.omit()

if (nrow(cor_data) > 2) {
  cor_matrix <- cor(cor_data)
  corrplot(cor_matrix, 
           method = "color",
           type = "upper",
           addCoef.col = "black",
           tl.col = "black",
           tl.srt = 45,
           title = "Correlation Matrix of Client Characteristics",
           mar = c(0, 0, 2, 0))
}

# ============================================================
# survival w risk table (maybe scrap?)
# ============================================================
# age groups with risk table
ggsurvplot(km_age,
           data = age_data,
           conf.int = TRUE,
           risk.table = TRUE,
           risk.table.col = "strata",
           palette = c("red", "orange", "blue"),
           legend.title = "Age Group",
           legend.labs = c("Young Adult", "Middle Adult", "Senior"),
           xlab = "time (months) t",
           ylab = "est. probability of continued program use S(t)",
           title = "Survival by Age Group with Risk Table")



# ============================================================
# visits again
# ============================================================
monthly_composition <- dfinit %>%
  mutate(
    visit_month = factor(format(time, "%B"), levels = month.name),
    client_type = ifelse(id_fix %in% client_summary$id_fix[client_summary$total_visits == 1], 
                         "One-time", "Returning")
  ) %>%
  group_by(visit_month, client_type) %>%
  summarise(count = n(), .groups = 'drop') %>%
  filter(!is.na(visit_month))

ggplot(monthly_composition, aes(x = visit_month, y = count, fill = client_type)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_fill_manual(values = c("One-time" = "#E74C3C", "Returning" = "#3498DB")) +
  labs(title = "Monthly Visits: One-time vs Returning Clients",
       x = "Month",
       y = "Number of Visits",
       fill = "Client Type") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

library(cluster)
library(factoextra)
library(zoo)
library(pROC)

# ============================================================
# cluster 
# ============================================================
# features for clustering
cluster_data <- client_summary %>%
  filter(!is.na(age_type), !is.na(income_type)) %>%
  mutate(
    age_young = ifelse(age_type == "Young Adult", 1, 0),
    age_middle = ifelse(age_type == "Middle Adult", 1, 0),
    age_senior = ifelse(age_type == "Senior", 1, 0),
    inc_low = ifelse(income_type == "Low", 1, 0),
    inc_med = ifelse(income_type == "Medium", 1, 0),
    inc_high = ifelse(income_type == "High", 1, 0)
  ) %>%
  select(id_fix, total_visits, time_months, household_size,
         age_young, age_middle, age_senior,
         inc_low, inc_med, inc_high) %>%
  na.omit()

# scale
cluster_scaled <- cluster_data %>%
  select(-id_fix) %>%
  scale()

# optimal number of clusters
wss <- sapply(1:10, function(k) {
  kmeans(cluster_scaled, centers = k, nstart = 25)$tot.withinss
})

elbow_data <- data.frame(k = 1:10, wss = wss)

ggplot(elbow_data, aes(x = k, y = wss)) +
  geom_line(color = "steelblue", size = 1.5) +
  geom_point(color = "steelblue", size = 3) +
  labs(title = "Elbow Method for Optimal Clusters",
       x = "Number of Clusters k",
       y = "Within-Cluster Sum of Squares") +
  theme_minimal()

# k-means fclustering
set.seed(123)
kmeans_result <- kmeans(cluster_scaled, centers = 3, nstart = 25)

# cluster labels
cluster_data$cluster <- as.factor(kmeans_result$cluster)

# merge back with original data
client_clusters <- client_summary %>%
  inner_join(cluster_data %>% select(id_fix, cluster), by = "id_fix")

# characterize
cat("\n--- Cluster Characteristics ---\n")
cluster_summary <- client_clusters %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    avg_visits = round(mean(total_visits), 2),
    avg_time = round(mean(time_months), 2),
    avg_household = round(mean(household_size), 2),
    pct_young = round(mean(age_type == "Young Adult", na.rm = TRUE) * 100, 1),
    pct_senior = round(mean(age_type == "Senior", na.rm = TRUE) * 100, 1),
    pct_low_income = round(mean(income_type == "Low", na.rm = TRUE) * 100, 1),
    dropout_rate = round(mean(uncensored, na.rm = TRUE) * 100, 1),
    .groups = 'drop'
  )
print(cluster_summary)

# visual
fviz_cluster(list(data = cluster_scaled, cluster = kmeans_result$cluster),
             palette = c("#E74C3C", "#3498DB", "#2ECC71"),
             ellipse.type = "convex",
             ggtheme = theme_minimal(),
             main = "Client Segmentation by Visit Patterns")

# survival curves 
km_cluster <- survfit(Surv(time_months, uncensored) ~ cluster, data = client_clusters)

# base R survival plot
plot(km_cluster, 
     col = c("#E74C3C", "#3498DB", "#2ECC71"),
     lwd = 2,
     xlab = "Time (months)",
     ylab = "Survival Probability",
     main = "Survival by Client Segment")
legend("topright", 
       legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
       col = c("#E74C3C", "#3498DB", "#2ECC71"),
       lwd = 2)

# ============================================================
# logistic regression
# ============================================================

logit_data <- client_summary %>%
  filter(!is.na(age_type), !is.na(income_type)) %>%
  mutate(
    dropout = uncensored,
    age_young = age_type == "Young Adult",
    age_senior = age_type == "Senior",
    income_low = income_type == "Low",
    income_high = income_type == "High"
  )

logit_model <- glm(dropout ~ age_young + age_senior + income_low + income_high + 
                     household_size + total_visits,
                   data = logit_data, family = binomial())

cat("\n--- Logistic Regression Results ---\n")
print(summary(logit_model))

odds_ratios <- exp(cbind(OR = coef(logit_model), confint(logit_model)))
cat("\n--- Odds Ratios ---\n")
print(round(odds_ratios, 3))

# ROC Curve
logit_data$predicted_prob <- predict(logit_model, type = "response")
roc_obj <- roc(logit_data$dropout, logit_data$predicted_prob)
plot(roc_obj, main = "ROC Curve for Dropout Prediction", col = "steelblue", lwd = 2)
auc_value <- auc(roc_obj)
legend("bottomright", legend = paste("AUC =", round(auc_value, 3)), 
       bty = "n", text.col = "steelblue")

# ============================================================
# time series analysis
# ============================================================
dfinit <- dfinit %>%
  left_join(client_summary %>% select(id_fix, first_visit), by = "id_fix") %>%
  mutate(first_visit_flag = time == first_visit)

cat("\n========================================\n")
cat("TIME SERIES ANALYSIS OF DAILY VISITS\n")
cat("========================================\n")

# daily time series
daily_visits <- dfinit %>%
  mutate(visit_date = as.Date(time)) %>%
  group_by(visit_date) %>%
  summarise(
    total_visits = n(),
    unique_clients = n_distinct(id_fix),
    new_clients = sum(first_visit_flag, na.rm = TRUE),
    avg_household = mean(num_people, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(visit_date)

# missing dates
if(nrow(daily_visits) > 0) {
  all_dates <- data.frame(
    visit_date = seq(min(daily_visits$visit_date), 
                     max(daily_visits$visit_date), 
                     by = "day")
  )
  
  daily_visits_full <- all_dates %>%
    left_join(daily_visits, by = "visit_date") %>%
    mutate(across(c(total_visits, unique_clients, new_clients), 
                  ~ ifelse(is.na(.), 0, .)))
  
  # 7-day moving average
  daily_visits_full <- daily_visits_full %>%
    mutate(
      ma_7day = rollmean(total_visits, 7, fill = NA, align = "right"),
      ma_14day = rollmean(total_visits, 14, fill = NA, align = "right")
    )
  
  # time series plot with trend
  p_ts <- ggplot(daily_visits_full, aes(x = visit_date)) +
    geom_col(aes(y = total_visits), fill = "grey80", alpha = 0.7) +
    geom_line(aes(y = ma_7day, color = "7-day MA"), size = 1.2, na.rm = TRUE) +
    geom_line(aes(y = ma_14day, color = "14-day MA"), size = 1, na.rm = TRUE) +
    geom_smooth(aes(y = total_visits, color = "Trend"), method = "loess", 
                span = 0.3, se = FALSE, size = 1.5, na.rm = TRUE) +
    scale_color_manual(values = c("7-day MA" = "#E74C3C", 
                                  "14-day MA" = "#3498DB",
                                  "Trend" = "#2ECC71")) +
    labs(title = "Daily Visits with Moving Averages",
         x = "Date",
         y = "Number of Visits",
         color = "") +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  print(p_ts)
  
  # day of week pattern
  daily_visits_full$dow <- weekdays(daily_visits_full$visit_date)
  dow_summary <- daily_visits_full %>%
    group_by(dow) %>%
    summarise(avg_visits = mean(total_visits, na.rm = TRUE)) %>%
    mutate(dow = factor(dow, levels = c("Monday", "Tuesday", "Wednesday", 
                                        "Thursday", "Friday", "Saturday", "Sunday")))
  
  p_dow <- ggplot(dow_summary, aes(x = dow, y = avg_visits)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    labs(title = "Average Visits by Day of Week",
         x = "Day",
         y = "Average Daily Visits") +
    theme_minimal()
  
  print(p_dow)
  
  cat("\nDaily visits summary:")
  cat("\nTotal days with visits:", nrow(daily_visits))
  cat("\nAverage daily visits:", round(mean(daily_visits$total_visits), 1))
  cat("\nMax daily visits:", max(daily_visits$total_visits))
}

# ============================================================
# program growth analysis
# ============================================================

# monthly growth metrics
monthly_metrics <- dfinit %>%
  mutate(visit_month = floor_date(time, "month")) %>%
  group_by(visit_month) %>%
  summarise(
    total_visits = n(),
    unique_clients = n_distinct(id_fix),
    new_clients = sum(first_visit_flag, na.rm = TRUE),
    returning_clients = unique_clients - new_clients,
    avg_household = mean(num_people, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    retention_rate = round(returning_clients / lag(unique_clients) * 100, 1)
  )

cat("\n--- Monthly Growth Metrics ---\n")
print(monthly_metrics)

# growth visualization
if(nrow(monthly_metrics) > 1) {
  monthly_long <- monthly_metrics %>%
    pivot_longer(cols = c(total_visits, unique_clients, new_clients),
                 names_to = "metric",
                 values_to = "value")
  
  p_growth <- ggplot(monthly_long, aes(x = visit_month, y = value, color = metric)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    scale_color_manual(values = c("total_visits" = "#2ECC71",
                                  "unique_clients" = "#3498DB",
                                  "new_clients" = "#E74C3C")) +
    labs(title = "Program Growth Over Time",
         x = "Month",
         y = "Count",
         color = "Metric") +
    theme_minimal()
  
  print(p_growth)
}

# ============================================================
# new v returning
# ============================================================
new_vs_returning <- dfinit %>%
  group_by(month) %>%
  summarise(
    total_visits = n(),
    new_clients = sum(first_visit_flag, na.rm = TRUE),
    returning_clients = total_visits - new_clients,
    pct_new = round(new_clients / total_visits * 100, 1),
    .groups = 'drop'
  )

cat("\n--- New vs Returning Clients by Month ---\n")
print(new_vs_returning)

if(nrow(new_vs_returning) > 0) {
  p_new_return <- ggplot(new_vs_returning, aes(x = factor(month))) +
    geom_bar(aes(y = total_visits, fill = "Total Visits"), stat = "identity", alpha = 0.5) +
    geom_bar(aes(y = new_clients, fill = "New Clients"), stat = "identity") +
    labs(title = "New vs Returning Clients by Month",
         x = "Month",
         y = "Number of Visits") +
    scale_fill_manual(values = c("Total Visits" = "gray", "New Clients" = "steelblue")) +
    theme_minimal()
  
  print(p_new_return)
}
