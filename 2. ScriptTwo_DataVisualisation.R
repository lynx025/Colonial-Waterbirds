## ----------------------------------------------------------- ##
## ---- Script One ----
## ----------------------------------------------------------- ##

## ----------------------------------------------------------- ##
#### Steps Completed ####
##   STEP ONE. DATA WRANGLING    
##   STEP TWO. DATA SAVING FOR FUTURE USAGE 
## ----------------------------------------------------------- ##

## ----------------------------------------------------------- ##
#### Project Description ####
##   Shilbli Sadik - Colonial Waterbird Project    
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Dependencies ####
library("tidyverse")
library("dplyr")
library("stringr")
library("ggplot2")
library("ggpubr")
library("RColorBrewer")
library("patchwork")
library("treemapify")
library("circlize")
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Plotting Grammar ####
rm(list = ls())
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Load Data ####
load("FGD_dataset_cleaned.RData")
# ?read.csv
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Figure 1. colony, participants and family number per division ####
colnames(data2)
str(data2$colonynumber)
str(data2$division)
str(data2$participant)
str(data2$familyno)

sum(data2$participant)
mean(data2$participant)
sd(data2$participant)

range(data2$familyno[data2$familyno != 0], na.rm = TRUE)
mean(data2$familyno)
sd(data2$familyno)

data2 %>%
    group_by(division) %>%
    summarise(
        n_colonies = n(),
        total_participants = sum(participant, na.rm = TRUE),
        mean_participants = mean(participant, na.rm = TRUE),
        sd_participants = sd(participant, na.rm = TRUE),
        total_families = sum(familyno, na.rm = TRUE),
        mean_families = mean(familyno, na.rm = TRUE),
        sd_families = sd(familyno, na.rm = TRUE)
    )

# Mean and SD of number of colonies per division
data2 %>%
    group_by(division) %>%
    summarise(n_colonies = n()) %>%
    summarise(
        mean_colonies = mean(n_colonies),
        sd_colonies = sd(n_colonies)
    ) %>%
    print()

data2 %>%
    group_by(division) %>%
    summarise(n_colonies = n()) %>%
    print()

###### ________ Summaries per division ###### 
summary_df <- data2 %>%
        group_by(division) %>%
        summarise(n_colonies = n(),
                  n_families = n_distinct(familyno),
                  mean_participants = mean(participant, na.rm = TRUE),
                  se_participants = sd(participant, na.rm = TRUE) / sqrt(n()),
                  se_families = sd(familyno, na.rm = TRUE)/sqrt(n()))

###### ________ Figure1A. Number of colonies per division ###### 
p1 <- ggplot(summary_df, aes(x = division, y = n_colonies)) +
        geom_col(fill = "#6A9FB5", alpha = 0.5) +
        geom_text(aes(label = n_colonies), 
                  vjust = -0.5, 
                  size =0) +
        labs(x = "", y = "no. of waterbird colonies",
             title = "A") +
        theme_minimal(base_size = 16)  +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold"),
              axis.title.y = element_text(color = "gray40", size = 16),
              axis.text.x = element_text(angle = 0, color = "gray50",
                                         hjust = 0.5),
              axis.text.y = element_text(angle = 90, color = "gray50",
                                         hjust = 0.5))

###### ________ Figure1B. Mean participants per division ###### 
p2 <- ggplot(summary_df, aes(x = division, y = mean_participants)) +
        geom_col(fill = "#E79676", alpha = 0.5) +
        geom_errorbar(aes(ymin = mean_participants - se_participants,
                          ymax = mean_participants + se_participants),
                          width = 0.05, linewidth = 0.2) +
        geom_point(size = 1, color = "gray50") +
        labs(x = "",
             y = "mean no. of focus-group discussion participants",
             title = "B") +
        theme_minimal(base_size = 15)  +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold"),
              axis.title.y = element_text(color = "gray40", size = 16),
              axis.text.x = element_text(angle = 0, color = "gray50",
                                         hjust = 0.5),
              axis.text.y = element_text(angle = 90, color = "gray50", 
                                         hjust = 0.5))

###### ________ Figure1C. Mean number of families ###### 
p3 <- ggplot(summary_df, aes(x = division, y = n_families)) +
        geom_col(fill = "#8DA0CB", alpha = 0.5) +
        geom_errorbar(aes(ymin = n_families - se_families,
                          ymax = n_families + se_families),
                      width = 0.05, linewidth = 0.2) +
        geom_point(size = 1, color = "gray50") +
        labs(x = "",
             y = "mean no. of families living within <500 m of colonies",
             title = "C") +
        theme_minimal(base_size = 15) +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold"),
              axis.title.y = element_text(color = "gray40", size = 16),
              axis.text.x = element_text(angle = 0, color = "gray50",
                                         hjust = 0.5),
              axis.text.y = element_text(angle = 90, color = "gray50",
                                         hjust = 0.5))

###### ________ Combine panels ###### 
final_plot <- p1 + p2 + p3
        plot_annotation(title = "")

final_plot
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Figure 2. threats across divisions ####
str(data2$treefelling)
str(data2$tf_severity)
str(data2$neststealing)
str(data2$ns_severity)
str(data2$eggstealing)
str(data2$es_severity)
str(data2$chickstealing)
str(data2$cs_severity)
str(data2$adulthunting)
str(data2$ah_severity)
table(data2$adulthunting)
table(data2$ah_severity)
str(data2$poisoning)
str(data2$ps_severity)
table(data2$ps_severity)
table(data2$poisoning)

###### ________ Combine all types of 'stealing' threats ###### 
data2 <- data2 %>%
        mutate(
                stealing = ifelse(neststealing == "Y" | eggstealing == "Y" | chickstealing == "Y", "Y", "N"),
                stealing_severity = pmax(
                        case_when(ns_severity == "Absent" ~ 0,
                                  ns_severity == "Very Low" ~ 1,
                                  ns_severity == "Low" ~ 2,
                                  ns_severity == "High" ~ 3,
                                  ns_severity == "Very High" ~ 4),
                        case_when(es_severity == "Absent" ~ 0,
                                  es_severity == "Very Low" ~ 1,
                                  es_severity == "Low" ~ 2,
                                  es_severity == "High" ~ 3,
                                  es_severity == "Very High" ~ 4),
                        case_when(cs_severity == "Absent" ~ 0,
                                  cs_severity == "Very Low" ~ 1,
                                  cs_severity == "Low" ~ 2,
                                  cs_severity == "High" ~ 3,
                                  cs_severity == "Very High" ~ 4)))

###### ________ Convert numeric severity back to factor for plotting ###### 
data2 <- data2 %>%
        mutate(stealing_severity = factor(stealing_severity,
                                          levels = 0:4,
                                          labels = c("Absent", "Very Low", 
                                                     "Low", "High", 
                                                     "Very High")))
table(data2$stealing)
table(data2$stealing_severity)

###### ________ Define presence and severity columns ###### 
presence_cols_new <- c("treefelling", "adulthunting", "poisoning", "stealing")
severity_cols_new <- c("tf_severity", "ah_severity", "ps_severity", "stealing_severity")

###### ________ Long format for presence ###### 
presence_long <- data2 %>%
        select(division, all_of(presence_cols_new)) %>%
        pivot_longer(cols = all_of(presence_cols_new),
                     names_to = "threat",
                     values_to = "presence") %>%
        mutate(threat = factor(threat,
                               levels = presence_cols_new,
                               labels = c("Tree felling", "Adult hunting", "Poisoning", "Stealing")))

## Summarize presence by division and threat
presence_summary <- presence_long %>%
    group_by(division, threat) %>%
    summarise(n_colonies = sum(presence == "Y"), .groups = "drop")

absence_summary <- presence_long %>%
    group_by(division, threat) %>%
    summarise(n_colonies = sum(presence == "N"), .groups = "drop")

## Check
head(presence_summary)
head(absence_summary)


###### ________ Plotting ###### 
ggplot(presence_summary, aes(x = division, y = n_colonies, fill = threat)) +
        geom_col(position = "stack", alpha = 0.5) +
        scale_fill_manual(
                values = c("Tree felling" = "#6A9FB5", 
                           "Adult hunting" = "#E79676", 
                           "Poisoning" = "#B85C38", 
                           "Stealing" = "#8CC63F"),
                labels = c("Tree felling" = "Habitat Loss",
                           "Adult hunting" = "Hunting",
                           "Poisoning" = "Poisoning",
                           "Stealing" = "Stealing")) +
        labs(x = "", y = "no. of colonies affected", 
             fill = "Threat") +
        theme_minimal(base_size = 15) +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold"),
              axis.title.y = element_text(color = "gray40", size = 18),
              axis.text.x = element_text(angle = 0, color = "gray50",size = 17,
                                         hjust = 0.5),
              axis.text.y = element_text(angle = 90, color = "gray50", size = 17,
                                         hjust = 0.5),
              legend.title = element_blank(),
              legend.text = element_text(color = "gray50"))+
        coord_flip()


## ----------------------------------------------------------- ##
#### Figure 3. threat severity across divisions ####
###### ________ Long format for severity ######
severity_cols <- c("tf_severity", "ah_severity", "ps_severity", "stealing_severity")
severity_num <- function(x) case_when(
        x == "Absent" ~ 0,
        x == "Very Low" ~ 1,
        x == "Low" ~ 2,
        x == "High" ~ 3,
        x == "Very High" ~ 4,
        TRUE ~ NA_real_)

## create a temporary numeric copy to preserve original columns
data_tmp <- data2 %>%
        mutate(across(all_of(severity_cols), ~ as.character(.)))  # ensure character

## create severity_long_f3: categorical severities (one row per colony × threat)
severity_long_f3 <- data_tmp %>%
        select(division, all_of(severity_cols)) %>%
        pivot_longer(cols = all_of(severity_cols),
                     names_to = "threat",
                     values_to = "severity") %>%
        mutate(
                # label threats for plotting (categorical)
                threat = factor(threat,
                                levels = severity_cols,
                                labels = c("Tree felling", "Adult hunting", "Poisoning", "Stealing")),
                # ensure severity factor in the right order
                severity = case_when(
                        severity == "Absent" ~ "Absent",
                        severity == "Very Low" ~ "Very Low",
                        severity == "Low" ~ "Low",
                        severity == "High" ~ "High",
                        severity == "Very High" ~ "Very High",
                        TRUE ~ NA_character_),
                severity = factor(severity, levels = c("Absent", "Very Low", 
                                                       "Low", 
                                                       "High", "Very High")))

###### ________ Severity summary ######
severity_summary_f3 <- severity_long_f3 %>%
        group_by(threat, severity) %>%
        summarise(n_colonies = n(), .groups = "drop")

###### ________ Named vector for labeller ######
threat_labels <- c(
        "Tree felling" = "Habitat Loss",
        "Adult hunting" = "Hunting",
        "Poisoning" = "Poisoning",
        "Stealing" = "Stealing")

###### ________ Letters for facets ######
facet_letters <- c(
        "Tree felling" = "A",
        "Adult hunting" = "B",
        "Poisoning" = "C",
        "Stealing" = "D")

###### ________ Keep factor levels for plotting (bottom to top) ######
severity_summary_f3$severity <- factor(severity_summary_f3$severity,
                                       levels = c("Absent", "Very Low", 
                                                  "Low", 
                                                  "High", 
                                                  "Very High"))

###### ________ Plotting (Figure 3) ######
p_fig3 <- ggplot(severity_summary_f3, aes(x = n_colonies, y = severity, fill = severity)) +
        geom_col(alpha = 0.8) +
        facet_wrap(~threat, labeller = labeller(threat = facet_letters)) +
        scale_fill_brewer(palette = "Reds", direction = 1,  # normal color gradient
                          guide = guide_legend(reverse = TRUE)) +  # reverse legend only
        labs(x = "no. of colonies affected", y = "", fill = "Severity") +
        theme_minimal(base_size = 15) +
        theme(
                text = element_text(family = "Times New Roman"),
                strip.text = element_text(face = "bold", size = 14, hjust = 0),
                axis.title = element_text(color = "gray40", size = 18),
                axis.text.x = element_text(angle = 0, size = 17, color = "gray50", hjust = 0.5),
                axis.text.y = element_text(color = "gray50", hjust = 0.5, size = 17),
                legend.title = element_blank(),
                legend.text = element_text(size = 12, color = "gray50"),
                panel.spacing.y = unit(1, "lines"),
                panel.spacing.x = unit(2, "lines"))

# print Figure 3
p_fig3


## ----------------------------------------------------------- ##
#### Figure 4. weighted (%) threat severity heatmap across divisions ####
###### ________ Define severity columns and labels ######
threat_labels_human <- c(
        "tf_severity" = "Habitat Loss",
        "ah_severity" = "Hunting",
        "ps_severity" = "Poisoning",
        "stealing_severity" = "Stealing")

###### ________ Convert severity to numeric (create numeric columns *_num) ######
data2_num <- data2 %>%
        mutate(across(all_of(severity_cols), ~ severity_num(as.character(.)), .names = "{.col}_num"))

###### ________ Reshape to long format for Figure 4 ######
## use the numeric columns (ends_with("_num")) and 
## map them back to the original names
severity_long_f4 <- data2_num %>%
        select(division, ends_with("_num")) %>%
        pivot_longer(cols = -division, names_to = "threat_num", values_to = "sev_num") %>%
        mutate(
                # remove trailing "_num" to recover original severity column names
                threat_clean = sub("_num$", "", threat_num),
                # map to human-readable threat labels (same order as severity_cols)
                threat = factor(threat_clean,
                                levels = names(threat_labels_human),
                                labels = unname(threat_labels_human[ names(threat_labels_human) ]))) %>%
        select(-threat_num, -threat_clean)

###### ________ Weighted severity (% of maximum possible)  ######
weighted_sev_f4 <- severity_long_f4 %>%
        group_by(division, threat) %>%
        summarise(
                total_sev = sum(sev_num, na.rm = TRUE),
                n_colonies = n(),
                max_possible = n_colonies * 4,      # maximum score 4 per colony
                weighted_perc = (total_sev / max_possible) * 100,
                .groups = "drop")

###### ________ Heatmap (Figure 4) ######
p_fig4 <- ggplot(weighted_sev_f4, aes(x = threat, y = division, fill = weighted_perc)) +
        geom_tile(color = "white") +
        scale_fill_gradient(low = "white", high = "red",
                limits = c(0, 100),
                name = "Weighted\nSeverity (%)") +
        labs(x = "", y = "") +
        theme_minimal(base_size = 16) +
        theme(
                text = element_text(family = "Times New Roman"),
                axis.text.x = element_text(angle = 0, color = "gray50", size = 17),
                axis.text.y = element_text(angle = 90, hjust = 0.5, color = "gray50", size = 17),
                legend.title = element_text(color = "gray40", size = 12),
                legend.text = element_text(size = 11, color = "gray40"))

## print Figure 4
p_fig4
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Figure 5. treemap for reasons of tolerance ####
###### ________ Define reason columns ######
reason_cols <- c(
        "goodforenv", "socialrecognition", "humanereason",
        "personalrecreation", "becauseprotected",
        "religiousreason", "willcuttree")

###### ________ Convert all reason columns to character ######
data2 <- data2 %>%
        mutate(across(all_of(reason_cols), as.character))

###### ________ Create unified 'conservation_perspective' ######
data2 <- data2 %>%
        rowwise() %>%
        mutate(
                conservation_perspective = {
                        selected <- reason_cols[which(str_trim(toupper(c_across(all_of(reason_cols)))) == "Y")]
                        if (length(selected) == 0) "NoData" else paste(selected, collapse = ", ")
                }
        ) %>%
        ungroup()

###### ________ Standardize ordering inside combined labels ######
data2 <- data2 %>%
        rowwise() %>%
        mutate(
                conservation_perspective =
                        paste(sort(str_split(conservation_perspective, ",\\s*")[[1]]),
                              collapse = ", ")
        ) %>%
        ungroup()

###### ________ Expand into long format (remove NoData) ######
data_long <- data2 %>%
        filter(conservation_perspective != "NoData") %>%
        mutate(reason_list = str_split(conservation_perspective, ",\\s*")) %>%
        select(colonynumber, reason_list) %>%
        unnest(reason_list)

###### ________ Count number of colonies per reason ######
data_count <- data_long %>%
        group_by(reason_list) %>%
        summarise(colony_count = n_distinct(colonynumber), .groups = "drop")

data_count <- data_count %>%
        mutate(
                reason_label = recode(reason_list,
                                      "goodforenv" = "environmental benefit",
                                      "humanereason" = "humane concern",
                                      "becauseprotected" = "protected by law",
                                      "religiousreason" = "religious belief",
                                      "socialrecognition" = "social recognition",
                                      "personalrecreation" = "personal satisfaction",
                                      "willcuttree" = "intent to cut tree"))

###### ________ Treemap (Figure 5) ###### 
treemap_plot = ggplot(data_count,
       aes(area = colony_count,
           fill = reason_list,
           label = paste0(reason_label, "\n", colony_count))) +
        geom_treemap(colour = "white", size = 5, alpha = 0.75) +
        geom_treemap_text(
                colour = "white", 
                place = "centre",
                grow = F,
                min.size = 0,
                size = 18,
                family = "Times New Roman",
                fontface = "bold",
                alpha = 1) +
        scale_fill_manual(
                values = c(
                        "goodforenv" = "#B85C38",
                        "humanereason" = "#8CC63F",
                        "becauseprotected" = "#3C78D8",
                        "religiousreason" = "#A64D79",
                        "socialrecognition" = "#F1C232",
                        "personalrecreation" = "#6AA84F",
                        "willcuttree" = "#D9534F"),
                labels = c(
                        "goodforenv" = "environmental benefit",
                        "humanereason" = "humane concern",
                        "becauseprotected" = "protected by law",
                        "religiousreason" = "religious belief",
                        "socialrecognition" = "social recognition",
                        "personalrecreation" = "personal satisfaction",
                        "willcuttree" = "intent to cut tree")) +
        labs(title = "") +
        theme_minimal(base_size = 16) +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold", color = "gray40", size = 20),
              legend.position = "none",
              panel.background = element_rect(fill = "white", color = NA))

ggsave("treemap.png",
       plot = treemap_plot,
       width = 10, height = 8, units = "in",
       dpi = 300)  # high resolution
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### Figure 6. Chord diagram conservation_perspective ######
table(data2$conservation_perspective)

###### ________ Prepare long data ###### 
data_long <- data2 %>%
        filter(conservation_perspective != "NoData") %>%
        mutate(reason_list = str_split(conservation_perspective, ",\\s*")) %>%
        select(colonynumber, reason_list) %>%
        unnest(reason_list) %>%
        mutate(reason_list = str_trim(reason_list))

###### ________  Create colony-wise pair combinations ###### 
pairs <- data_long %>%
        group_by(colonynumber) %>%
        summarise(reason_list = list(reason_list), .groups = "drop") %>%
        mutate(pairs = map(reason_list, ~ {
                x <- unique(.x)
                if(length(x) < 2) return(NULL)
                t(combn(x, 2)) %>% as.data.frame()})) %>%
        select(pairs) %>%
        unnest(pairs) %>%
        rename(from = V1, to = V2)

###### ________ Summarize co-occurrence counts ###### 
link_data <- pairs %>%
        group_by(from, to) %>%
        summarise(weight = n(), .groups="drop")

###### ________ Create single reason counts (self-links) ###### 
single_links <- data_long %>%
        group_by(reason_list) %>%
        summarise(weight = n_distinct(colonynumber), .groups = "drop") %>%
        rename(node = reason_list)

###### ________ Recode labels for publication-quality ###### 
recode_labels <- c(
        "goodforenv" = "environmental benefit",
        "humanereason" = "humane concern",
        "becauseprotected" = "protected by law",
        "religiousreason" = "religious belief",
        "socialrecognition" = "social recognition",
        "personalrecreation" = "personal satisfaction",
        "willcuttree" = "intent to cut tree")

link_data <- link_data %>%
        mutate(from = recode(from, !!!recode_labels),
                to   = recode(to,   !!!recode_labels))

single_links <- single_links %>%
        mutate(node = recode(node, !!!recode_labels))

###### ________ Generate all unique nodes ###### 
all_nodes <- sort(unique(c(link_data$from, link_data$to, single_links$node)))

###### ________ Create adjacency matrix ###### 
adj_matrix <- matrix(0, nrow = length(all_nodes), ncol = length(all_nodes),
                     dimnames = list(all_nodes, all_nodes))

###### ________ Fill co-occurrence counts ###### 
for(i in seq_len(nrow(link_data))){
        f_idx <- match(link_data$from[i], all_nodes)
        t_idx <- match(link_data$to[i], all_nodes)
        adj_matrix[f_idx, t_idx] <- link_data$weight[i]}

###### ________ Add self-links (diagonal) for single reasons ###### 
for(node in single_links$node){
        adj_matrix[node, node] <- single_links$weight[single_links$node == node]}

write.csv(adj_matrix, "adj_matrix_tolerance.csv")

###### ________ Define sector order & colors ###### 
sector_order <- c(
        "environmental benefit",
        "humane concern",
        "protected by law",
        "religious belief",
        "social recognition",
        "personal satisfaction",
        "intent to cut tree")

sector_colors <- c(
        "environmental benefit" = "#B85C38",
        "humane concern" = "#8CC63F",
        "protected by law" = "#3C78D8",
        "religious belief" = "#A64D79",
        "social recognition" = "#F1C232",
        "personal satisfaction" = "#6AA84F",
        "intent to cut tree" = "#D9534F")

###### ________ Plot chord diagram (Figure 6) ###### 
png("chord_diagram.png",
    width = 10, height = 10, units = "in", res = 300)
circos.clear()
circos.par(start.degree = 90,
           gap.degree = rep(25, length(sector_order)),
           track.margin = c(0.02, 0.02),
           track.height = 0.01)

chordDiagram(
        adj_matrix,
        order = sector_order,
        grid.col = sector_colors,
        transparency = 0.6,
        link.border = NA,
        link.lwd = 0.5,
        annotationTrack = "grid",
        self.link = 1,
        preAllocateTracks = list(track.height = 0.1),
        link.zindex = 1,
        link.arr.lty = 1)

###### ________ add publication-quality labels
circos.trackPlotRegion(
        track.index = 1,
        panel.fun = function(x, y) {
                sector_name <- get.cell.meta.data("sector.index")
                circos.text(
                        x = mean(get.cell.meta.data("xlim")),
                        y = get.cell.meta.data("ylim")[1] + 0.2,
                        labels = sector_name,
                        facing = "bending",
                        niceFacing = TRUE,
                        adj = c(0.5, 0.5),
                        cex = 1.7,
                        col = "gray50",
                        font = 1,
                        family = "Times New Roman")},bg.border = NA)
dev.off()
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### Figure 7. Treemap humanproblem ######
table(data2$mainhumanproblem)
data2 <- data2 %>%
        mutate(
                mainhumanproblem = tolower(mainhumanproblem),  # lowercase
                mainhumanproblem = case_when(
                        str_detect(mainhumanproblem, "fish dies|tree dies|no fruits") ~ "farming damage",
                        TRUE ~ mainhumanproblem))

###### ________ expand multiple problems (comma-separated) into long format ######
data_long <- data2 %>%
        filter(mainhumanproblem != "nodata") %>%  # remove any placeholder
        mutate(problem_list = str_split(mainhumanproblem, ",\\s*")) %>%
        select(colonynumber, problem_list) %>%
        unnest(problem_list)

###### ________ count colonies per problem ######
data_count <- data_long %>%
        group_by(problem_list) %>%
        summarise(colony_count = n_distinct(colonynumber), .groups = "drop")

###### ________ map to readable labels (all lowercase for consistency) ######
data_count <- data_count %>%
        mutate(problem_label = problem_list)  # labels are already lowercase

####### ________ define color palette (from your previous set) ######
problem_colors <- c(
        "farming damage" = "#B85C38",        # environmental benefit color
        "strong stench" = "#8CC63F",         # humane concern color
        "movement difficulty" = "#3C78D8",   # protected by law color
        "roof damage" = "#A64D79"            # religious belief color
)

###### ________ create treemap (Figure 7) ######
treemap_plot <- ggplot(data_count,
                       aes(area = colony_count,
                           fill = problem_list,
                           label = paste0(problem_label, "\n", colony_count))) +
        geom_treemap(colour = "white", size = 5, alpha = 0.75) +
        geom_treemap_text(
                colour = "white",
                place = "centre",
                grow = FALSE,
                min.size = 0,
                size = 18,
                family = "Times New Roman",
                fontface = "bold",
                alpha = 1
        ) +
        scale_fill_manual(
                values = problem_colors,
                labels = names(problem_colors)
        ) +
        labs(title = "") +
        theme_minimal(base_size = 16) +
        theme(
                text = element_text(family = "Times New Roman"),
                plot.title = element_text(face = "bold", color = "gray40", size = 20),
                legend.position = "none",
                panel.background = element_rect(fill = "white", color = NA)
        )

###### ________ save high-resolution image ######
ggsave("treemap_humanproblem.png",
       plot = treemap_plot,
       width = 10, height = 8,
       units = "in", dpi = 300)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### Figure 8. Chord diagram humanproblem #####
###### ________ Preprocess humanproblem ###### 
data2 <- data2 %>%
        mutate(mainhumanproblem = tolower(mainhumanproblem)) %>%
        rowwise() %>%
        mutate(mainhumanproblem = paste(sort(str_split(mainhumanproblem, ",\\s*")[[1]]), collapse = ", ")) %>%
        ungroup() %>%
        mutate(mainhumanproblem = case_when(
                str_detect(mainhumanproblem, "fish dies|tree dies|no fruits") ~ "farming damage",
                TRUE ~ mainhumanproblem))

###### ________ Prepare long data ###### 
data_long <- data2 %>%
        filter(mainhumanproblem != "nodata") %>%
        mutate(problem_list = str_split(mainhumanproblem, ",\\s*")) %>%
        select(colonynumber, problem_list) %>%
        unnest(problem_list) %>%
        mutate(problem_list = str_trim(problem_list))

###### ________ Create colony-wise pair combinations ###### 
pairs <- data_long %>%
        group_by(colonynumber) %>%
        summarise(problem_list = list(problem_list), .groups = "drop") %>%
        mutate(pairs = map(problem_list, ~ {
                x <- unique(.x)
                if(length(x) < 2) return(NULL)
                t(combn(x, 2)) %>% as.data.frame()
        })) %>%
        select(pairs) %>%
        unnest(pairs) %>%
        rename(from = V1, to = V2)

###### ________ Summarize co-occurrence counts ###### 
link_data <- pairs %>%
        group_by(from, to) %>%
        summarise(weight = n(), .groups="drop")

###### ________ Create single problem counts (self-links) ###### 
single_links <- data_long %>%
        group_by(problem_list) %>%
        summarise(weight = n_distinct(colonynumber), .groups = "drop") %>%
        rename(node = problem_list)

###### ________ Generate all unique nodes ###### 
all_nodes <- sort(unique(c(link_data$from, link_data$to, single_links$node)))

###### ________ Create adjacency matrix ###### 
adj_matrix <- matrix(0, nrow = length(all_nodes), ncol = length(all_nodes),
                     dimnames = list(all_nodes, all_nodes))

###### ________ Fill co-occurrence counts ###### 
for(i in seq_len(nrow(link_data))){
        f_idx <- match(link_data$from[i], all_nodes)
        t_idx <- match(link_data$to[i], all_nodes)
        adj_matrix[f_idx, t_idx] <- link_data$weight[i]
}

###### ________ Add self-links (diagonal) ###### 
for(node in single_links$node){
        adj_matrix[node, node] <- single_links$weight[single_links$node == node]
}

write.csv(adj_matrix, "adj_matrix_problems.csv")
adj_matrix

###### ________ Ensure sector_order matches adj_matrix row/col names ###### 
# Get all unique nodes from adjacency matrix
all_nodes <- sort(unique(c(rownames(adj_matrix), colnames(adj_matrix))))

# If you want a custom order, ensure all nodes are included
sector_order <- all_nodes  

# Assign colors for each node (must match all nodes)
# Example colors (update as needed)
sector_colors <- c(
        "strong stench" = "#8CC63F",       # humane concern color
        "movement difficulty" = "#3C78D8", # protected by law color
        "roof damage" = "#A64D79",         # religious belief color
        "farming damage" = "#B85C38",       # environmental benefit color
        "no problem" = "gray50" 
        )

# Subset to nodes actually present in the matrix
sector_colors <- sector_colors[all_nodes]

###### ________ Plot chord diagram (Figure 8) ###### 
png("chord_humanproblem.png",
    width = 10, height = 10, units = "in", res = 300)

circos.clear()
circos.par(
        start.degree = 90,
        gap.degree = rep(25, length(sector_order)),
        track.margin = c(0.02, 0.02),
        track.height = 0.01)

chordDiagram(
        adj_matrix,
        order = sector_order,
        grid.col = sector_colors,
        transparency = 0.6,
        link.border = NA,
        link.lwd = 0.5,
        annotationTrack = "grid",
        self.link = 1,
        preAllocateTracks = list(track.height = 0.1),
        link.zindex = 1,
        link.arr.lty = 1)

###### ________ Add publication-quality labels ###### 
circos.trackPlotRegion(
        track.index = 1,
        panel.fun = function(x, y) {
                sector_name <- get.cell.meta.data("sector.index")
                circos.text(
                        x = mean(get.cell.meta.data("xlim")),
                        y = get.cell.meta.data("ylim")[1] + 0.2,
                        labels = sector_name,
                        facing = "bending",
                        niceFacing = TRUE,
                        adj = c(0.5, 0.5),
                        cex = 1.7,
                        col = "gray50",
                        font = 1,
                        family = "Times New Roman"
                )},
        bg.border = NA)

dev.off()
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### Figure 9. Treemap conservation measure #####
table(data2$conservationmeasure)

###### ________ Convert all to lowercase ###### 
data2$conservationmeasure <- tolower(data2$conservationmeasure)

###### ________ Fix known typos ######
data2$conservationmeasure <- str_replace_all(
        data2$conservationmeasure,
        c("awareness" = "awareness programme",
          "resque center" = "rescue center",
          "law enforchment" = "law enforcement",
          "habitat protection" = "habitat protection"))  # optionally standardize further
data_long <- data2 %>%
        filter(conservationmeasure != "no intervention") %>%
        mutate(measure_list = str_split(conservationmeasure, ",\\s*")) %>%
        unnest(measure_list) %>%
        mutate(measure_list = str_trim(measure_list))
table(data_long$measure_list)

###### ________ Count colonies per measure (including "no intervention") ######
data_count <- data_long %>%
        group_by(measure_list) %>%
        summarise(colony_count = n_distinct(colonynumber), .groups = "drop")

###### ________ Optional: recode labels for publication-quality ###### 
measure_labels <- c(
        "awareness" = "awareness programme",
        "habitat protection" = "habitat protection",
        "law enforcement" = "law enforcement",
        "rescue center" = "rescue center",
        "sheds" = "sheds",
        "sign board" = "sign board",
        "community engagement" = "community participation",
        "no intervention" = "no intervention")

data_count <- data_count %>%
        mutate(measure_label = recode(measure_list, !!!measure_labels))

###### ________ Assign colors (add a color for "no intervention") ######
measure_colors <- c(
        "awareness programme" = "#B85C38",
        "habitat protection" = "#8CC63F",
        "law enforcement" = "#3C78D8",
        "rescue center" = "#A64D79",
        "sheds" = "#F1C232",
        "sign board" = "#6AA84F",
        "community engagement" = "#D9534F",
        "no intervention" = "#999999"  # gray for clarity
)

###### ________ Treemap (Figure 9) ######
treemap_plot <- ggplot(data_count,
                       aes(area = colony_count,
                           fill = measure_list,
                           label = paste0(measure_label, "\n", colony_count))) +
        geom_treemap(colour = "white", size = 5, alpha = 0.75) +
        geom_treemap_text(
                colour = "white",
                place = "centre",
                grow = F,
                min.size = 0,
                size = 18,
                family = "Times New Roman",
                fontface = "bold",
                alpha = 1) +
        scale_fill_manual(values = measure_colors) +
        labs(title = "") +
        theme_minimal(base_size = 16) +
        theme(
                text = element_text(family = "Times New Roman"),
                plot.title = element_text(face = "bold", color = "gray40", size = 20),
                legend.position = "none",
                panel.background = element_rect(fill = "white", color = NA)
        )

###### ________ save plot ###### 
ggsave("conservationmeasure_treemap.png",
       plot = treemap_plot,
       width = 10, height = 8, units = "in",
       dpi = 300)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### Figure 10. Chord diagram conservation measure #####
###### ________ Prepare long data (split measures, remove "no intervention") ######
data_long <- data2 %>%
        filter(tolower(conservationmeasure) != "no intervention") %>%
        mutate(measure_list = str_split(conservationmeasure, ",\\s*")) %>%
        select(colonynumber, measure_list) %>%
        unnest(measure_list) %>%
        mutate(measure_list = str_trim(tolower(measure_list)))

###### ________ Generate colony-wise pair combinations ######
pairs <- data_long %>%
        group_by(colonynumber) %>%
        summarise(measure_list = list(measure_list), .groups = "drop") %>%
        mutate(pairs = map(measure_list, ~ {
                x <- unique(.x)
                if(length(x) < 2) return(NULL)
                t(combn(x, 2)) %>% as.data.frame()
        })) %>%
        select(pairs) %>%
        unnest(pairs) %>%
        rename(from = V1, to = V2)

###### ________ Summarize co-occurrence counts ######
link_data <- pairs %>%
        group_by(from, to) %>%
        summarise(weight = n(), .groups="drop")

###### ________ Single measure counts (self-links) ######
single_links <- data_long %>%
        group_by(measure_list) %>%
        summarise(weight = n_distinct(colonynumber), .groups = "drop") %>%
        rename(node = measure_list)

###### ________ Generate all unique nodes ######
all_nodes <- sort(unique(c(link_data$from, link_data$to, single_links$node)))

###### ________ Create adjacency matrix ######
adj_matrix <- matrix(0, nrow = length(all_nodes), ncol = length(all_nodes),
                     dimnames = list(all_nodes, all_nodes))

###### ________ Fill co-occurrence counts ######
for(i in seq_len(nrow(link_data))){
        f_idx <- match(link_data$from[i], all_nodes)
        t_idx <- match(link_data$to[i], all_nodes)
        adj_matrix[f_idx, t_idx] <- link_data$weight[i]
}

###### ________ Add self-links (diagonal)  ######
for(node in single_links$node){
        adj_matrix[node, node] <- single_links$weight[single_links$node == node]
}


adj_matrix
write.csv(adj_matrix, "adj_matrix_conmeasure.csv")

###### ________ Define sector order & colors ###### 
sector_order <- all_nodes  # alphabetical or custom order

sector_colors <- c(
        "awareness programme" = "#B85C38",
        "habitat protection" = "#8CC63F",
        "law enforcement" = "#3C78D8",
        "rescue center" = "#A64D79",
        "sheds" = "#F1C232",
        "sign board" = "#6AA84F",
        "community engagement" = "#D9534F"
)

###### ________ Plot chord diagram ###### 
png("conservationmeasure_chord.png",
    width = 10, height = 10, units = "in", res = 300)

circos.clear()
circos.par(
        start.degree = 90,
        gap.degree = rep(25, length(sector_order)),
        track.margin = c(0.02, 0.02),
        track.height = 0.01)

chordDiagram(
        adj_matrix,
        order = sector_order,
        grid.col = sector_colors,
        transparency = 0.6,
        link.border = NA,
        link.lwd = 0.5,
        annotationTrack = "grid",
        self.link = 1,
        preAllocateTracks = list(track.height = 0.1),
        link.zindex = 1,
        link.arr.lty = 1)

###### ________ Add publication-quality labels ###### 
circos.trackPlotRegion(
        track.index = 1,
        panel.fun = function(x, y) {
                sector_name <- get.cell.meta.data("sector.index")
                circos.text(
                        x = mean(get.cell.meta.data("xlim")),
                        y = get.cell.meta.data("ylim")[1] + 0.2,
                        labels = sector_name,
                        facing = "bending",
                        niceFacing = TRUE,
                        adj = c(0.5, 0.5),
                        cex = 1.7,
                        col = "gray50",
                        font = 1,
                        family = "Times New Roman"
                )
        },
        bg.border = NA
)

dev.off()
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### Figure 11. Annual compensation #####
range(data2$compensation)
table(data2$compensation)

range(data2$est_annual_compensation)
mean(data2$est_annual_compensation)
sd(data2$est_annual_compensation)

mean(data2$est_annual_compensation)/bdt_to_usd
sd(data2$est_annual_compensation)/bdt_to_usd
(sd(data2$est_annual_compensation)/bdt_to_usd)/sqrt(211)
table(data2$division)

# SD describes variation within the sample.
# SE describes variation of the mean estimate, 
# not of individual data points.

###### ________ Summarize compensation per division
# summary_comp <- data2 %>%
#         group_by(division) %>%
#         summarise(
#                 mean_comp = mean(est_annual_compensation, na.rm = TRUE),
#                 se_comp = sd(est_annual_compensation, na.rm = TRUE)/sqrt(n()),
#                 n_colonies = n()
#         )

# summary_comp <- data2 %>%
#     group_by(division) %>%
#     summarise(
#         mean_comp = mean(est_annual_compensation, na.rm = TRUE),
#         se_comp = sd(est_annual_compensation, na.rm = TRUE) /
#             sqrt(sum(!is.na(est_annual_compensation))),
#         n_colonies = sum(!is.na(est_annual_compensation))
#     )

summary_comp <- data2 %>%
    group_by(division) %>%
    summarise(
        n_colonies = n(),   # total colonies in the division (keep this!)
        n_nonzero = sum(est_annual_compensation > 0, na.rm = TRUE),
        n_colonies_nonzero = sum(est_annual_compensation != 0, na.rm = TRUE),
        mean_comp = mean(est_annual_compensation[est_annual_compensation > 0], na.rm = TRUE),
        sd_comp = sd(est_annual_compensation[est_annual_compensation > 0], na.rm = TRUE),
        se_comp = sd(est_annual_compensation[est_annual_compensation > 0], na.rm = TRUE) /
            sqrt(sum(est_annual_compensation > 0, na.rm = TRUE))
    )



unique(data2$est_annual_compensation)

###### ________ plot (Figure 11)
p_comp <- ggplot(summary_comp, 
                 aes(x = paste0(division, " (", n_colonies_nonzero, ")"), 
                     y = mean_comp)) +
        geom_col(fill = "#76B7E8", alpha = 0.5) +
        geom_errorbar(aes(ymin = mean_comp - se_comp, ymax = mean_comp + se_comp),
                      width = 0.05, linewidth = 0.2) +
        geom_point(size = 1, color = "gray50") +
        labs(x = "",
             y = "mean annual compensation (BDT)",
             title = "") +
        theme_minimal(base_size = 15) +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold"),
              axis.title.y = element_text(color = "gray40", size = 16),
              axis.text.x = element_text(angle = 0, color = "gray50",
                                         hjust = 0.5),
              axis.text.y = element_text(angle = 90, color = "gray50", 
                                         hjust = 0.5))+
        coord_flip()

p_comp


###### ________ Set exchange rate
bdt_to_usd <- 122  # update as needed

###### ________ Convert mean and SE to USD
summary_comp <- summary_comp %>%
        mutate(
                mean_comp_usd = mean_comp / bdt_to_usd,
                sd_comp_usd = sd_comp / bdt_to_usd,
                se_comp_usd   = se_comp / bdt_to_usd
        )

###### ________ plot in USD (Figure 11)
p_comp_usd <- ggplot(summary_comp, 
                     aes(x = paste0(division, " (", n_colonies_nonzero, ")"), 
                         y = mean_comp_usd)) +
        geom_col(fill = "#76B7E8", alpha = 0.5) +
        geom_errorbar(aes(ymin = mean_comp_usd - se_comp_usd,
                          ymax = mean_comp_usd + se_comp_usd),
                      width = 0.05, linewidth = 0.2) +
        geom_point(size = 1, color = "gray50") +
        labs(x = "",
             y = "mean annual compensation (USD)",
             title = "") +
        theme_minimal(base_size = 15) +
        theme(text = element_text(family = "Times New Roman"),
              plot.title = element_text(face = "bold"),
              axis.title.x = element_text(color = "gray40", size = 18),
              axis.text.x = element_text(angle = 0, color = "gray50",
                                         hjust = 0.5, size = 17),
              axis.text.y = element_text(angle = 90, color = "gray50", 
                                         hjust = 0.5, size = 17)) +
        coord_flip()

p_comp_usd
32+83+59+61
