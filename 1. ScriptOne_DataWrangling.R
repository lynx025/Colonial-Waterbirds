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
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### Plotting Grammar ####
rm(list = ls())
## ----------------------------------------------------------- ##

## ----------------------------------------------------------- ##
#### Load Data ####
data = read.csv(file = "FGD_Datasheet.csv", header = T, row.names = NULL)
# ?read.csv
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### STEP ONE. DATA WRANGLING ####

head(data)
str(data)
colnames(data)

## should have 235 rows
data = data[-(236:275), ]

## ----------------------------------------------------------- ##
###### ________ which districts ######
unique(data$District)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ how many participants ######
unique(data$participant)
sum(is.na(data$participant))
which(is.na(data$participant))
range(data$participant, na.rm = TRUE)
mean(data$participant, na.rm = TRUE)
sd(data$participant)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ how many families ###### 
unique(data$`familyno.`)
data = data %>%
        rename(familyno = `familyno.`)
unique(data$familyno)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ what is the population trend ######
unique(data$populationtrend)
data = data %>%
        mutate(populationtrend = 
                       str_trim(populationtrend)) %>%  # remove leading and trailing spaces
        mutate(populationtrend = 
                       case_when(
                               populationtrend %in%  "Shrinking" ~ 
                                       "Decreasing",
                               populationtrend %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ populationtrend   # keep other themes unchanged
                       ))
unique(data$populationtrend)
table(data$populationtrend)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ perc of anthropogenic threats ######
unique(data$anthropogenicthreat)
table(data$anthropogenicthreat)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
##### ________ perc of tree felling threats
unique(data$treefelling)
table(data$treefelling)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ perc of tree felling severity ######
unique(data$tf_severity)
data = data %>%
        mutate(tf_severity = 
                       str_trim(tf_severity)) %>%  # remove leading and trailing spaces
        mutate(tf_severity = 
                       case_when(
                               tf_severity %in%  "Very high" ~ 
                                       "Very High",
                               tf_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ tf_severity   # keep other themes unchanged
                       ))
unique(data$tf_severity)
table(data$tf_severity)
table(data$treefelling)

# unique(data$`Felling of nesting tree-Very Low`)
# data = data %>%
#         mutate(`Felling of nesting tree-Very Low` = 
#                        str_trim(`Felling of nesting tree-Very Low`)) %>%  # remove leading and trailing spaces
#         mutate(`Felling of nesting tree-Very Low` = 
#                        case_when(
#                                `Felling of nesting tree-Very Low` %in%  "Felling of nesting tree" ~ 
#                                        "Very Low",
#                                TRUE ~ `Felling of nesting tree-Very Low`   # keep other themes unchanged
#                        ))
# unique(data$`Felling of nesting tree-Very Low`)
# table(data$`Felling of nesting tree-Very Low`)
# unique(data$`Felling of nesting tree-Low`)
# table(data$`Felling of nesting tree-Low`)
# unique(data$`Felling of nesting tree-High`)
# table(data$`Felling of nesting tree-High`)
# unique(data$`Felling of nesting tree-Very High`)
# table(data$`Felling of nesting tree-Very High`)

## NOTE: main two columns related to tree felling matched.
##       rest did not. 
##       proceeding with the main two column data entry.
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ nest stealing threats ######
unique(data$neststealing)
table(data$neststealing)
data = data %>%
        mutate(neststealing = 
                       str_trim(neststealing)) %>%  # remove leading and trailing spaces
        mutate(neststealing = 
                       case_when(
                               neststealing %in%  "0" ~ 
                                       "N",
                               TRUE ~ neststealing   # keep other themes unchanged
                       ))
unique(data$neststealing)
table(data$neststealing)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ perc of nest stealing severity ######
unique(data$ns_severity)
data = data %>%
        mutate(ns_severity= 
                       str_trim(ns_severity)) %>%  # remove leading and trailing spaces
        mutate(ns_severity= 
                       case_when(
                               ns_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ ns_severity  # keep other themes unchanged
                       ))
unique(data$ns_severity)
table(data$neststealing)
table(data$ns_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ egg stealing threats ######
unique(data$eggstealing)
table(data$eggstealing)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ perc of egg stealing ######
unique(data$es_severity)
table(data$es_severity)
data = data %>%
        mutate(es_severity= 
                       str_trim(es_severity)) %>%  # remove leading and trailing spaces
        mutate(es_severity= 
                       case_when(
                               es_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ es_severity  # keep other themes unchanged
                       ))
unique(data$es_severity)
table(data$es_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ chick stealing threats ######
unique(data$chickstealing)
table(data$chickstealing)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
##### ________ perc chick stealing 
unique(data$cs_severity)
table(data$cs_severity)
data = data %>%
        mutate(cs_severity= 
                       str_trim(cs_severity)) %>%  # remove leading and trailing spaces
        mutate(cs_severity= 
                       case_when(
                               cs_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ cs_severity  # keep other themes unchanged
                       ))
unique(data$cs_severity)
table(data$cs_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ adult hunting threats ######
unique(data$adulthunting)
table(data$adulthunting)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ perc adult hunting ######
unique(data$ah_severity)
table(data$ah_severity)
data = data %>%
        mutate(ah_severity= 
                       str_trim(ah_severity)) %>%  # remove leading and trailing spaces
        mutate(ah_severity= 
                       case_when(
                               ah_severity %in%  "0" ~ 
                                       "Absent",
                               ah_severity %in%  "Hihg" ~ 
                                       "High",
                               TRUE ~ ah_severity  # keep other themes unchanged
                       ))
unique(data$ah_severity)
table(data$ah_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ poisoning threats ######
unique(data$poisoing)
table(data$poisoing)
data = data %>%
        rename(poisoning = poisoing) %>%
        mutate(poisoning= 
                       str_trim(poisoning)) %>%  # remove leading and trailing spaces
        mutate(poisoning= 
                       case_when(
                               poisoning %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ poisoning  # keep other themes unchanged
                       ))
unique(data$poisoning)
table(data$poisoning)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ perc of poisoning ###### 
unique(data$p_severity)
table(data$p_severity)
data = data %>%
        mutate(p_severity= 
                       str_trim(p_severity)) %>%  # remove leading and trailing spaces
        mutate(p_severity= 
                       case_when(
                               p_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ p_severity # keep other themes unchanged
                       ))
unique(data$p_severity)
table(data$p_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ natural threats ###### 
unique(data$naturalthreat)
table(data$naturalthreat)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ premonsoonstorm ######
unique(data$premonsoonstorm)
table(data$premonsoonstorm)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ perc of premonsoonstorm ###### 
unique(data$ps_severity)
table(data$ps_severity)
data = data %>%
        mutate(ps_severity= 
                       str_trim(ps_severity)) %>%  # remove leading and trailing spaces
        mutate(ps_severity= 
                       case_when(
                               ps_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ ps_severity # keep other themes unchanged
                       ))
unique(data$ps_severity)
table(data$ps_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ predation ######
unique(data$predation)
table(data$predation)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ predation threats ######
unique(data$p_severity.1)
table(data$p_severity.1)

data = data %>%
        rename(pr_severity = p_severity.1) %>%
        mutate(pr_severity= 
                       str_trim(pr_severity)) %>%  # remove leading and trailing spaces
        mutate(pr_severity = 
                       case_when(
                               pr_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ pr_severity  # keep other themes unchanged
                       ))
unique(data$pr_severity)
table(data$pr_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ chick falling threats ######
unique(data$chickfalling)
table(data$chickfalling)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ perc chick falling threat ######
unique(data$cf_severity)
table(data$cf_severity)

data = data %>%
        mutate(cf_severity= 
                       str_trim(cf_severity)) %>%  # remove leading and trailing spaces
        mutate(cf_severity = 
                       case_when(
                               cf_severity %in%  "Very low" ~ 
                                       "Very Low",
                               cf_severity %in%  "0" ~ 
                                       "Absent",
                               TRUE ~ cf_severity  # keep other themes unchanged
                       ))
unique(data$cf_severity)
table(data$cf_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ nest abandonment ######
unique(data$Nest.abandoned.Very.Low)
unique(data$Nest.abandoned.Low) 
unique(data$Nest.abandoned.High) 
unique(data$Nest.abandoned.Very.High)             
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ create column nest abandonment ######
data = data %>%
        mutate(
                # Create a 'nestabandonment' column:
                # start with "absent", then replace with "present"
                # where either Very.Low or High has a "Y"
                nestabandonment = case_when(
                        Nest.abandoned.Very.Low == "Y" ~ "Y",
                        Nest.abandoned.Low == "Y" ~ "Y",
                        TRUE ~ "N"),
                na_severity = case_when(
                        Nest.abandoned.Very.Low == "Y" ~ "Very Low",
                        Nest.abandoned.Low == "Y" ~ "Low",
                        TRUE ~ "Absent"
                )
        )
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ disease ###### 
unique(data$Disease.Very.Low)
unique(data$Disease.Low)
unique(data$Disease.High)
unique(data$Disease.Very.High)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ lack of fish ###### 
unique(data$Lack.of.fish.nearby.Very.Low)
table(data$Lack.of.fish.nearby.Very.Low)
unique(data$Lack.of.fish.nearby.Low)
table(data$Lack.of.fish.nearby.Low)
unique(data$Lack.of.fish.nearby.High)
table(data$Lack.of.fish.nearby.High)
unique(data$Lack.of.fish.nearby.Very.High)
table(data$Lack.of.fish.nearby.Very.High)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ create columns disease and lackoffish ###### 
data = data %>%
        mutate(
                # Create a 'disease' column: all entries "absent"
                disease = "N",
                d_severity = "Absent",
                
                # Create a 'lackoffish' column:
                # start with "absent", then replace with "present"
                # where either Very.Low or High has a "Y"
                lackoffish = case_when(
                        Lack.of.fish.nearby.Low == "Y" ~ "Y",
                        Lack.of.fish.nearby.High == "Y" ~ "Y",
                        TRUE ~ "Absent"),
                lf_severity = case_when(
                                Lack.of.fish.nearby.Low == "Y" ~ "Low",
                                Lack.of.fish.nearby.High == "Y" ~ "High",
                                TRUE ~ "Absent"
                )
        )
table(data$disease)
table(data$d_severity)
table(data$lackoffish)
table(data$lf_severity)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ thunderbolt and hailstorm ###### 
table(data$thunderbolt)
table(data$hailstorm)
data = data %>%
        mutate(hailstorm = 
                       case_when(
                               hailstorm %in%  "Absent" ~ 
                                       "N",
                               TRUE ~ hailstorm  # keep other themes unchanged
                       ))
table(data$thunderbolt)
table(data$hailstorm) 

data = data %>%
        mutate(
                thunder_hail = case_when(
                        thunderbolt == "Y" & hailstorm == "Y" ~ "Both",
                        thunderbolt == "Y" & hailstorm != "Y" ~ "Thunderbolt",
                        hailstorm == "Y" & thunderbolt != "Y" ~ "Hailstorm",
                        TRUE ~ "Absent"
                )
        )

table(data$thunder_hail)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: goodforenv ###### 
table(data$goodforenv)
unique(data$goodforenv)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: socialrecognition ###### 
table(data$socialrecognition)
unique(data$socialrecognition)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: humanereason ###### 
table(data$humanereason)
unique(data$humanereason)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: personalrecreation ###### 
table(data$personalrecreation)
unique(data$personalrecreation)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
##### ________ reason: becauseprotected
table(data$becauseprotected)
unique(data$becauseprotected)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: religiousreason ###### 
table(data$religiousreason)
unique(data$religiousreason)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: willcuttree ###### 
## NOTE: important component of sankey diagram 
table(data$willcuttree)
unique(data$willcuttree)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- #
###### ________ reason: littering ###### 
## NOTE: ?? where to put it in the analyses ??
table(data$littering)
unique(data$littering)
## ----------------------------------------------------------- #


## ----------------------------------------------------------- ##
###### ________ mainhumanproblem ######
unique(data$mainhumanproblem)

## fixing spelling mistake
data = data %>%
        mutate(
                mainhumanproblem = case_when(
                        mainhumanproblem %in% "Strong stench, Movement difficulty due to bird's droppings" ~ 
                                "Strong stench, Movement difficulty",
                        mainhumanproblem %in%  "Strong stench, No Fruits" ~ "Strong stench, No fruits",
                        mainhumanproblem %in% "Strong stench " ~ "Strong stench",
                        mainhumanproblem %in% "Strong stench, Roof damage," ~ "Strong stench, Roof damage",
                        mainhumanproblem %in% "Strong stench, Roof damage, Fishe dies" ~  
                                "Strong stench, Roof damage, Fish dies",
                        mainhumanproblem %in% "Strong stench, No fruits, Fish die, Roof damage" ~
                                "Strong stench, No fruits, Fish dies, Roof damage",
                        mainhumanproblem %in% "Strong stench, No fruits, Roof damage, Movement difficulty " ~
                                "Strong stench, No fruits, Roof damage, Movement difficulty",
                        mainhumanproblem %in% "Srtrong stench, Trees dies" ~ "Strong stench, Tree dies",
                        mainhumanproblem %in% "Strong stech, No fruits" ~ "Strong stench, No fruits",
                        mainhumanproblem %in% "Strrong stench, Roof damage" ~ "Strong stench, Roof damage",
                        mainhumanproblem %in% "Srtong stench, Movement difficulty" ~ 
                                "Strong stench, Movement difficulty",
                        mainhumanproblem %in% "Strong stench, Trees dies" ~ "Strong stench, Tree dies",
                        mainhumanproblem %in% "Strong stench, Movement difficulty, " ~
                                "Strong stench, Movement difficulty",
                        mainhumanproblem %in% "Strong stench, Tree dies, Movement difficulty" ~ 
                                "Strong stench, Movement difficulty, Tree dies",
                        mainhumanproblem %in% "Strong stench, No fruits, Tree dies"  ~
                                "Strong stench, Tree dies, No fruits",
                        mainhumanproblem %in% "Strong stench, Roof damage, Trees dies" ~
                                "Strong stench, Roof damage, Tree dies",
                        mainhumanproblem %in% "Habitat Loss, Roof damage, Strong stench" ~
                                "Strong stench, Roof damage",
                        TRUE ~ mainhumanproblem
                )
        )
unique(data$mainhumanproblem)
table(data$mainhumanproblem)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ threats to colony ###### 
unique(data$colonythreat)
table(data$colonythreat)

## fixing typing mistake
data = data %>%
        mutate(
                colonythreat = case_when(
                        colonythreat %in% "Habitat Loss" ~ 
                                "Habitat loss",
                        colonythreat %in% "Habitat loss " ~ 
                                "Habitat loss",
                        colonythreat %in% "Habtat loss, Hunting" ~ 
                                "Habitat loss, Hunting",
                        colonythreat %in% "Disturbance and habitat loss" ~
                                 "Disturbance, Habitat loss",
                        colonythreat %in% "Habitat loss, Trees dies, Hunting" ~ 
                                 "Habitat loss, Hunting",
                        colonythreat %in% "Human disturbance for photography" ~ 
                                "Disturbance",
                        colonythreat %in% "Poisoning" ~ 
                                "Hunting",
                        TRUE ~ colonythreat
                )
        )
unique(data$colonythreat)
table(data$colonythreat)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### ________ recommended conservation measures ###### 
unique(data$conservationmeasure)

## fixing typing mistakes
data = data %>%
        mutate(
                conservationmeasure = case_when(
                        conservationmeasure %in% "Habitat protection, Sing board, Awareness" ~ 
                                "Habitat protection, Sign board, Awareness",
                        conservationmeasure %in% "Habitat protection " ~ 
                                "Habitat protection",
                        conservationmeasure %in% "Habitat protection, Sign board, Awareness " ~ 
                                "Habitat protection, Sign board, Awareness",
                        conservationmeasure %in% "Habitat protection, awareness" ~
                                "Habitat protection, Awareness",
                        conservationmeasure %in% "Habitat protection, Sign board,  Awareness; Rescue center" ~ 
                                "Habitat protection, Sign board,  Awareness, Rescue center",
                        conservationmeasure %in% "Habitat protection, Sheed building" ~
                                "Habitat protection, Sheds",
                        conservationmeasure %in% "Habitat Protection" ~
                                "Habitat protection",
                        conservationmeasure %in% "Habitat Protection, Sign board, Awareness, Law enforcement, Watcher" ~
                                "Habitat protection, Sign board, Awareness, Law enforcement, Watcher",
                        conservationmeasure %in% "Habitat Protection, Sign board, Awareness" ~
                                "Habitat protection, Sign board, Awareness",
                        conservationmeasure %in% "Habitat Protection, Sign board, Awareness, Shed" ~
                                "Habitat Protection, Sign board, Awareness, Sheds",
                        conservationmeasure %in% "Habitat protection, Shed, Rescue center" ~
                                "Habitat protection, Sheds, Rescue center",
                        conservationmeasure %in% "Habitat protection  " ~ "Habitat protection",
                        conservationmeasure %in% "Habitat protection,  Sign board, Awareness, Rescue center" ~
                                "Habitat protection, Sign board, Awareness, Rescue center",
                        conservationmeasure %in% "Habitat protection, Sign board, Awareness, Shed" ~
                                "Habitat protection, Sign board, Awareness, Sheds",
                        conservationmeasure %in% "Habitat protection, Sign board, Awareness,  Rescue center" ~
                                "Habitat protection, Sign board, Awareness, Rescue center",
                        conservationmeasure %in% "Habitat protection, Sign board, Awareness,  Rescue center, Watcher" ~
                                "Habitat protection, Sign board, Awareness, Rescue center, Watcher",
                        conservationmeasure %in% "Habitat protection, Sign board, Awareness,  Rescue center, Sheds, Law enforcement, Watcher" ~
                                "Habitat protection, Sign board, Awareness, Rescue center, Sheds, Law enforcement, Watcher",
                        conservationmeasure %in% "Habitat protection, Sign board, Awareness,  Rescue center, Sheds, Law enforcement" ~
                                "Habitat protection, Sign board, Awareness, Rescue center, Sheds, Law enforcement",
                        TRUE ~ conservationmeasure
                )
        )
unique(data$conservationmeasure)

## sorting the keywords alphabetically
data = data %>%
        mutate(
                # Create or replace the 'conservationmeasure' column
                conservationmeasure = sapply(conservationmeasure, function(x) {
                        
                        # if the cell is empty or NA, return it unchanged
                        if (is.na(x) || x == "") return(x)
                        
                        # otherwise:
                        x %>%
                                str_split(",\\s*") %>%   # a. Split the text at each comma (allowing spaces after commas)
                                unlist() %>%             # b. Convert the list of split parts into a character vector
                                str_trim() %>%           # c. Trim extra spaces from each keyword
                                .[order(tolower(.))] %>% # d. Sort alphabetically (case-insensitive using tolower)
                                paste(collapse = ", ")   # e. Join them back together with ", " as separator
                })
        )
unique(data$conservationmeasure)

## more renaming
data = data %>%
        mutate(
                conservationmeasure = case_when(
                        conservationmeasure %in% "awareness, Habitat protection, Rescue center, Sign board"  ~ 
                                "Awareness, Habitat protection, Rescue center, Sign board",
                        TRUE ~ conservationmeasure))
unique(data$conservationmeasure)
table(data$conservationmeasure)  

###### __________ str_replace_all() function ######
## important way of changing keywords
data = data %>%
        mutate(
                conservationmeasure = str_replace_all(
                        conservationmeasure,
                        c(
                                "Active collaboration" = "Community engagement",
                                "Watcher" = "Community engagement",
                                "Shed" = "Sheds", 
                                "Shedss" = "Sheds"
                        )
                )
        )
unique(data$conservationmeasure)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### __________ compensation ######
unique(data$compension)
table(data$compension)
range(data$est_annual_compensation)
mean(data$est_annual_compensation)
sd(data$est_annual_compensation)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
#### STEP TWO. DATA SAVING FOR FUTURE USAGE ####


## ----------------------------------------------------------- ##
###### __________ keep only necessary columnns ######
data2 <- data %>%
        select(
                colonynumber, District, latitude, longitude, 
                participant, familyno,
                colonyactive, 
                populationtrend,
                
                anthropogenicthreat, 
                treefelling, neststealing, tf_severity, ns_severity,
                eggstealing, es_severity, chickstealing, cs_severity,
                adulthunting, ah_severity, poisoning, p_severity,
                
                naturalthreat, 
                premonsoonstorm, ps_severity, predation, pr_severity,
                chickfalling, cf_severity, thunderbolt, hailstorm,
                disease, d_severity, lackoffish, lf_severity,
                thunder_hail, nestabandonment, na_severity,
                
                goodforenv, socialrecognition, humanereason,
                personalrecreation, becauseprotected, religiousreason,
                willcuttree, 
                
                littering, 
                
                mainhumanproblem, colonythreat,conservationmeasure, 
                
                compension, est_annual_compensation)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### __________ rename two columnns ######
data2 <- data2 %>%
              rename(district = District,
                     compensation = compension)
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### __________ create a division column ######
colnames(data2)
unique(data2$district)
data2 <- data2 %>%
        mutate(
                division = case_when(
                        district %in% c("Joypurhat", "Thakurgaon", "Panchagarh", 
                                        "Rangpur", "Lalmonirhat", "Nilmphamari", 
                                        "Gaibandha", "Dinajpur", "Kurigram") ~ "Rangpur",
                        
                        district %in% c("Rajshahi", "Chapainababganj", "Sirajganj", 
                                        "Natore", "Pabna", "Bogura", "Naogaon") ~ "Rajshahi",
                        
                        district %in% c("Mymensingh", "Sherpur", "Jamalpur", "Netrokona") ~ "Mymensingh",
                        
                        district %in% c("Sylhet", "Habiganj", "Moulvibazar", "Sunamganj") ~ "Sylhet",
                        
                        TRUE ~ NA_character_
                )
        )
unique(data2$division)

data2 <- data2 %>%
        mutate(poisoning = if_else(ps_severity != "Absent", "Y", "N"))
## ----------------------------------------------------------- ##


## ----------------------------------------------------------- ##
###### __________ save as csv and Rdata ######
write.csv(data2, "FGD_dataset_cleaned.csv", row.names = FALSE)
save(data2, file = "FGD_dataset_cleaned.RData")
load("FGD_dataset_cleaned.RData")
## ----------------------------------------------------------- ##


## colonynumber, district, latitude, longitude, division

## participant, familyno,

## colonyactive, populationtrend,

## anthropogenicthreat, 
## treefelling, neststealing, tf_severity, ns_severity,
## eggstealing, es_severity, chickstealing, cs_severity,
## adulthunting, ah_severity, poisoning, p_severity,

## naturalthreat, 
## premonsoonstorm, ps_severity, predation, pr_severity,
## chickfalling, cf_severity, thunderbolt, hailstorm,
## disease, d_severity, lackoffish, lf_severity,
## thunder_hail, nestabandonment, na_severity,


## goodforenv, socialrecognition, humanereason,
## personalrecreation, becauseprotected, religiousreason,
## willcuttree

## littering 

## mainhumanproblem

## colonythreat

## conservationmeasure, 
## compensation, est_annual_compensation 