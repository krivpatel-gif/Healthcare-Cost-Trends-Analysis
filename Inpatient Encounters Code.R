library(tidyverse)
inpatientencounters <- read.csv("inpatient_encounters.csv") 
glimpse(inpatientencounters)

summary <- inpatientencounters |>
  group_by(DGNS_CD)            |>
  summarize(count = n())
 

summary2 <- inpatientencounters |>
  group_by(DGNS_CD_DESC, ER_flag) |>
  summarize(
    count = n(),
    mean_LOS = mean(LOS, na.rm = TRUE),
    mean_CLM_TOT_CHRG_AMT = mean(CLM_TOT_CHRG_AMT, na.rm = TRUE),
    total_claim_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE),
    .groups = 'drop'
  )
total_claim_charge_all <- sum(er_visits$total_claim_charge, na.rm = TRUE)




er_visits <- summary2 |>
  filter(ER_flag == TRUE)

top10_er_by_charge <- inpatientencounters |>
  filter(ER_flag == TRUE) |>
  group_by(DGNS_CD_DESC) |>
  summarize(total_ER_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(total_ER_charge)) |>
  slice_head(n = 10) 
sum_top10 <- top10_er_by_charge |>
  summarize(sum_top10_ER_charge = sum(total_ER_charge, na.rm = TRUE)) |>
  pull(sum_top10_ER_charge)




non_er_visits <- summary2 |>
  filter(ER_flag == FALSE)


summary3 <- inpatientencounters |>
  group_by(YR, CLM_TOT_CHRG_AMT) |>
  summarize(count = n(), .groups = 'drop')

summary3 %>%
  ggplot(aes(x = YR, y = CLM_TOT_CHRG_AMT, size = count)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  labs(
    title = "Relationship Between Year and Insurance Charges",
    x = "Year",
    y = "Total Claim Charge Amount",
    size = "Count"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5)
  )



summary_avg <- summary3 %>%
  group_by(YR) %>%
  summarize(mean_charge = mean(CLM_TOT_CHRG_AMT), .groups = "drop")

summary_avg %>%
  ggplot(aes(x = YR, y = mean_charge)) +
  geom_line(color = "blue", linewidth = 1.2) +
  geom_point(color = "black", size = 3) +
  labs(
    title = "Average Insurance Charges Over the Years",
    x = "Year",
    y = "Average Total Claim Charge Amount"
  ) +
  theme_minimal()
file_path = "inpatient_encounters.csv"
df = pd.read_csv(file_path)



# packages
library(tidyverse)
library(scales)    # for percent formatting
library(broom)     # tidy test outputs


glimpse(inpatientencounters)

# ensure variable names used below exist: DGNS_CD_DESC, CLM_TOT_CHRG_AMT, ER_flag, YR, AGE, SEX, PAYER

# 2. create summary grouped by diagnosis and ER_flag
summary2 <- inpatientencounters %>%
  group_by(DGNS_CD_DESC, ER_flag) %>%
  summarize(
    count = n(),
    mean_LOS = mean(LOS, na.rm = TRUE),
    mean_CLM_TOT_CHRG_AMT = mean(CLM_TOT_CHRG_AMT, na.rm = TRUE),
    total_claim_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE),
    .groups = "drop"
  )

# filter ER visits only
er_visits <- summary2 %>% filter(ER_flag == TRUE)

# total ED charges (ER_flag == TRUE) across dataset
total_er_charge_all <- sum(er_visits$total_claim_charge, na.rm = TRUE)

# 3. top 10 diagnoses by total ER charge
top10_er_by_charge <- inpatientencounters %>%
  filter(ER_flag == TRUE) %>%
  group_by(DGNS_CD_DESC) %>%
  summarize(total_ER_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_ER_charge)) %>%
  slice_head(n = 10) %>%
  mutate(pct_of_total = total_ER_charge / sum(total_ER_charge))

# Print top10 and percent-of-full-dataset total
top10_er_by_charge
sum_top10 <- sum(top10_er_by_charge$total_ER_charge, na.rm = TRUE)
pct_top10_of_all <- sum_top10 / total_er_charge_all
pct_top10_of_all   # e.g., your 23,707,889 / 45,251,664 -> 0.524

# 4. Plot 1: bar chart top 10 by charge
top10_er_by_charge %>%
  mutate(DGNS_CD_DESC = fct_reorder(DGNS_CD_DESC, total_ER_charge)) %>%
  ggplot(aes(x = DGNS_CD_DESC, y = total_ER_charge)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(title = "Top 10 ER Diagnoses by Total Charge",
       x = NULL, y = "Total Claim Charge Amount")

# 5. Plot 2: percent-share cumulative (top 10 vs others)
topn <- 10
charges_by_diag <- inpatientencounters %>%
  filter(ER_flag == TRUE) %>%
  group_by(DGNS_CD_DESC) %>%
  summarize(total_ER_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_ER_charge)) %>%
  mutate(rank = row_number(),
         category = if_else(rank <= topn, paste0("Top ", topn), "Other"))

charges_by_diag %>%
  group_by(category) %>%
  summarize(sum_charge = sum(total_ER_charge), .groups = "drop") %>%
  mutate(pct = sum_charge / sum(sum_charge)) %>%
  ggplot(aes(x = "", y = pct, fill = category)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_y_continuous(labels = percent_format()) +
  labs(title = paste0("Share: Top ", topn, " diagnoses vs other (ER charges)"))

# 6. Plot 3: time trend for top 5 diagnoses
top5 <- top10_er_by_charge$DGNS_CD_DESC[1:5]
trend_df <- inpatientencounters %>%
  filter(ER_flag == TRUE, DGNS_CD_DESC %in% top5) %>%
  group_by(YR, DGNS_CD_DESC) %>%
  summarize(total_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE), .groups = "drop")

trend_df %>%
  ggplot(aes(x = YR, y = total_charge, color = DGNS_CD_DESC)) +
  geom_line(size = 1) +
  geom_point() +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(title = "Annual ER Charges for Top 5 Diagnoses", y = "Total Charges", x = "Year")

# 7. Plot 4: compare synthetic vs real charge distribution (ECDF)
# Suppose you have two datasets: synthetic_df and realworld_df (or you tag rows in the same dataset)
# Here is code if your CSV includes a column 'data_origin' with values "synthetic"/"real"
if("data_origin" %in% names(inpatientencounters)) {
  inpatientencounters %>%
    filter(ER_flag == TRUE) %>%
    ggplot(aes(x = CLM_TOT_CHRG_AMT, color = data_origin)) +
    stat_ecdf(size = 1) +
    scale_x_continuous(labels = dollar_format(prefix = "$")) +
    labs(title = "ECDF: Charge distribution by data origin (ER only)",
         x = "Claim charge amount", y = "ECDF")
}


top10 <- top10_er_by_charge$DGNS_CD_DESC

# Create a yearly trend dataset for those 10 diagnoses
trend_top10_df <- inpatientencounters %>%
  filter(ER_flag == TRUE, DGNS_CD_DESC %in% top10) %>%
  group_by(YR, DGNS_CD_DESC) %>%
  summarize(total_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE), .groups = "drop")

# Plot: Line chart for top 10 diagnostic categories over time
trend_top10_df %>%
  ggplot(aes(x = YR, y = total_charge, color = DGNS_CD_DESC, group = DGNS_CD_DESC)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::dollar_format(prefix = "$")) +
  labs(
    title = "Annual ER Spending for Top 10 Diagnoses",
    x = "Year",
    y = "Total Claim Charge Amount",
    color = "Diagnosis"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    legend.position = "right"
  )

top10 <- top10_er_by_charge$DGNS_CD_DESC

trend_top10_df <- inpatientencounters %>%
  filter(ER_flag == TRUE, DGNS_CD_DESC %in% top10) %>%
  group_by(YR, DGNS_CD_DESC) %>%
  summarize(
    total_charge = sum(CLM_TOT_CHRG_AMT, na.rm = TRUE),
    .groups = "drop"
  )




#Sankey Plot 
install.packages("networkD3")
library(networkD3)
library(dplyr)
library(readr)

# Load data
df <- read_csv("inpatient_encounters.csv")

# Convert columns
df <- df %>%
  mutate(
    DGNS_CD_DESC = as.character(DGNS_CD_DESC),
    YR = as.character(YR)
  )

# --------------------------------------------------
# STEP 1: Filter ONLY ED encounters
# --------------------------------------------------
df_ed <- df %>% filter(ER_flag == 1)

# --------------------------------------------------
# STEP 2: Top 10 diagnoses in ED
# --------------------------------------------------
top10_dx <- df_ed %>%
  count(DGNS_CD_DESC, sort = TRUE) %>%
  slice(1:10) %>%
  pull(DGNS_CD_DESC)

df_top10 <- df_ed %>% filter(DGNS_CD_DESC %in% top10_dx)

# --------------------------------------------------
# STEP 3: Charge categories
# --------------------------------------------------
df_top10 <- df_top10 %>%
  mutate(
    charge_cat = case_when(
      CLM_TOT_CHRG_AMT < 5000 ~ "Low Charges",
      CLM_TOT_CHRG_AMT >= 5000 & CLM_TOT_CHRG_AMT <= 20000 ~ "Medium Charges",
      CLM_TOT_CHRG_AMT > 20000 ~ "High Charges"
    )
  )

# --------------------------------------------------
# STEP 4: Build flows
# --------------------------------------------------

# Diagnosis → Year
flow1 <- df_top10 %>%
  group_by(DGNS_CD_DESC, YR) %>%
  summarise(value = n(), .groups = "drop") %>%
  rename(source = DGNS_CD_DESC, target = YR)

# Year → Charge Category
flow2 <- df_top10 %>%
  group_by(YR, charge_cat) %>%
  summarise(value = n(), .groups = "drop") %>%
  rename(source = YR, target = charge_cat)

# Ensure identical structure
flow1 <- flow1 %>% mutate(across(everything(), as.character))
flow2 <- flow2 %>% mutate(across(everything(), as.character))

# Combine flows
flows <- bind_rows(flow1, flow2)

# --------------------------------------------------
# STEP 5: Create nodes
# --------------------------------------------------
nodes <- data.frame(name = unique(c(flows$source, flows$target)))

flows$source_id <- match(flows$source, nodes$name) - 1
flows$target_id <- match(flows$target, nodes$name) - 1

# --------------------------------------------------
# STEP 6: Build Sankey
# --------------------------------------------------
sankeyNetwork(
  Links = flows %>% select(source_id, target_id, value),
  Nodes = nodes,
  Source = "source_id",
  Target = "target_id",
  Value = "value",
  NodeID = "name",
  fontSize = 12,
  nodeWidth = 30
)

  










