library(dplyr)
library(tidyr)

# 1️⃣ Ensure threat is character
presence_long <- presence_long %>%
        mutate(threat = as.character(threat))

# 2️⃣ Add a unique colony ID within each division
# This assumes your data is ordered so that each set of 4 rows corresponds to one colony
presence_long <- presence_long %>%
        group_by(division) %>%
        mutate(colony_id = (row_number() + 3) %/% 4) %>%  # integer division to group every 4 rows
        ungroup()

# 3️⃣ Pivot to wide format: one row per colony
presence_wide <- presence_long %>%
        pivot_wider(
                id_cols = c(division, colony_id),
                names_from = threat,
                values_from = presence
        )

# 4️⃣ Convert Y/N to 1/0
threat_cols <- c("Tree felling", "Adult hunting", "Poisoning", "Stealing")

presence_numeric <- presence_wide %>%
        mutate(across(all_of(threat_cols), ~ ifelse(. == "Y", 1, 0)))

# 5️⃣ Count number of threats per colony
presence_numeric <- presence_numeric %>%
        mutate(n_threats_present = rowSums(across(all_of(threat_cols)), na.rm = TRUE))

# 6️⃣ Overall summary
threats_summary_overall <- presence_numeric %>%
        group_by(n_threats_present) %>%
        summarise(n_colonies = n(), .groups = "drop") %>%
        mutate(description = case_when(
                n_threats_present == 0 ~ "No threats",
                n_threats_present == 1 ~ "At least 1 threat",
                n_threats_present == 2 ~ "At least 2 threats",
                n_threats_present == 3 ~ "At least 3 threats",
                n_threats_present == 4 ~ "All 4 threats"
        ))

# 7️⃣ Division-wise summary
threats_summary_division <- presence_numeric %>%
        group_by(division, n_threats_present) %>%
        summarise(n_colonies = n(), .groups = "drop") %>%
        mutate(description = case_when(
                n_threats_present == 0 ~ "No threats",
                n_threats_present == 1 ~ "At least 1 threat",
                n_threats_present == 2 ~ "At least 2 threats",
                n_threats_present == 3 ~ "At least 3 threats",
                n_threats_present == 4 ~ "All 4 threats"
        ))

# 8️⃣ View results
threats_summary_overall
threats_summary_division
