library(tidyverse)
library(ggtext)
#devtools::install_github("thomasp85/patchwork")
library(patchwork)
library(grid) # legend extraction
library(gridExtra) # legend extraction
library(taylor) # colour palettes
library(forcats)
library(ggforce)

# load data
data <- read.csv('data/data.csv')
#remove excludes
#data <- subset(data, include.exclude=="include")
#count(data, include.exclude)

# set overall colour palette limits
my_pal <- color_palette(c("#2c454a", "#577c84", "#a8bdbe", "#e2b8a2", "#ff9d78", "#e55634"))


#### Heat maps ####

#### species and country ##### 
#(figure 5)
# separate study species
country <- data
country$Study.country <- gsub("United Kingdom of Great Britain and Northern Ireland \\(the\\)", "United Kingdom", country$Study.country)
country$Study.country <- gsub("United States of America \\(the\\)", "United States of America", country$Study.country)
country <- separate_rows(country, Study.country, sep = ", ")
speciescountry <- separate_rows(country, Study.species, sep = ", ")
# set factor ordering
speciescountry$Study.species <- speciescountry$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Atlantic salmon (Salmo salar)",
                  "Salmon (unspecified)"))
speciescountry$Study.country <- speciescountry$Study.country %>%
  as.factor() %>%
  factor(levels=c("Morocco", 
                  "Japan", 
                  "Australia", "New Zealand", 
                  "Croatia", "Cyprus", "Denmark", "Finland", "France", "Greece", "Ireland", "Italy", "Norway", "Portugal", "Spain", "Sweden", "Turkey", "United Kingdom",
                  "Europe",
                  "Canada", "", "United States of America", 
                  "Argentina", "Chile",  
                  "Israel"))
# count species
speciescountry_count <- count(speciescountry, Study.country, Study.species)
speciescountry_count <- subset(speciescountry_count, Study.country!="")
speciescountry_count <- subset(speciescountry_count, Study.species!="")
speciescountry_count <- speciescountry_count[with(speciescountry_count, order(-n)), ]
# set palette
species_cols <- c(
  "Atlantic cod (Gadus morhua)" = "#2c454a",
  "Gilthead sea bream (Sparus aurata)" = "#6b8c92",
  "Sea bass (Dicentrus labrax)" = "#dee6e7",
  "Chinook salmon (Oncorhynchus tshawytscha)" = "#f2d9cd",
  "Chum salmon (Oncorhynchus keta)" = "#e5b49c",
  "Coho salmon (Oncorhynchus kisutch)" = "#f7a382",
  "Pink salmon (Oncorhynchus gorbuscha)" = "#f5825e",
  "Atlantic salmon (Salmo salar)" = "#e55634",
  "Salmon (unspecified)" = "#a95c35"
)
# save plot
jpeg(file="outputs/figures/figure5.jpg",
     width=30,
     height=17,
     units="cm",
     res=300)
ggplot(speciescountry_count, aes(x=n, y = Study.country, fill = Study.species)) +
  geom_bar(position='stack', stat='identity') +
  scale_y_discrete(limits=rev) +
  ylab("Study country") +
  xlab("Study count") +
  guides(fill = guide_legend(title = "Study species")) +
  theme_minimal() +
  theme(legend.text = element_markdown()) +
  scale_fill_manual(
    values = species_cols,
    labels = function(x) {
      x %>%
        gsub("\\(", "\\*\\(", .) %>%
        gsub("\\)", ")\\*", .) %>%
        gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
    })
dev.off()

#### close #####

#### production stage and species ####
#(figure 7)
species <- separate_rows(data, Study.species, sep = ", ")
production_species <- separate_rows(species, Production.stage, sep = ", ")
# count species
production_species_count <- count(production_species, Production.stage, Study.species)
production_species_count <- production_species_count[complete.cases(production_species_count), ]
production_species_count <- subset(production_species_count, Production.stage!="")
production_species_count <- subset(production_species_count, Study.species!="")
# set factor ordering
production_species_count$Study.species <- production_species_count$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Pink salmon (Oncorhynchus gorbuscha)",
                  "Atlantic salmon (Salmo salar)",
                  "Salmon (unspecified)"))
production_species_count$Production.stage <- production_species_count$Production.stage %>%
  as.factor() %>%
  factor(levels=c("Feed",
                  "Roe",
                  "Fry",
                  "Smolt",
                  "Adult",
                  "Processing",
                  "Not stated"))
# colour palette
palette <- color_palette(c("#2c454a", "#6b8c92", "#dee6e7", "#f2d9cd", "#f7a382", "#e55634", "#a95c35"))
# plot
# save plot
jpeg(file="outputs/figures/figure7.jpg",
     width=20,
     height=15,
     units="cm",
     res=300)
ggplot(production_species_count, aes(Production.stage, Study.species, fill= n)) + 
  geom_tile() +
  geom_text(label=production_species_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  ylab("Species") +
  xlab("Production stage") +
  theme_light() +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.y = element_markdown(),
        axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 
dev.off()

#### close ####

#### species and impact category ####
impactcat <- separate_rows(data, Impact.category, sep = ", ")
impactcat <- cbind(impactcat, str_split_fixed(impactcat$Impact.category, " \\> ", 3))
colnames(impactcat)[colnames(impactcat) == '1'] <- 'impact_broad'
colnames(impactcat)[colnames(impactcat) == '2'] <- 'impact_mid'
colnames(impactcat)[colnames(impactcat) == '3'] <- 'impact_fine'
# separate species
impactcatspecies <- separate_rows(impactcat, Study.species, sep = ", ")
# count impact category
impactcatspecies_count <- count(impactcatspecies, Impact.category, Study.species)
impactcatspecies_count <- impactcatspecies_count[complete.cases(impactcatspecies_count), ]
impactcatspecies_count <- impactcatspecies_count[impactcatspecies_count$Impact.category!="?", ]
impactcatspecies_count <- impactcatspecies_count[!(is.na(impactcatspecies_count$Impact.category) | impactcatspecies_count$Impact.category==""), ]
# set factor ordering
impactcatspecies_count$Study.species <- impactcatspecies_count$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Pink salmon (Oncorhynchus gorbuscha)",
                  "Atlantic salmon (Salmo salar)",
                  "Salmon (unspecified)"))
impactcatspecies_count$Impact.category <- impactcatspecies_count$Impact.category %>%
  as.factor() %>%
  factor(levels=c("Social > Attitudes > Ecological impacts",
                  "Social > Attitudes > General perceptions of aquaculture",
                  "Social > Attitudes > Socio-economic impacts",
                  "Social > Cultural practices",
                  "Social > Employment",
                  "Social > Inequality",
                  "Social > Land and resource access",
                  "Social > Local economy",
                  "Social > Poverty",
                  "Social > Traditional livelihoods",
                  "Social > Well-being",
                  "Ecological > Plants > Abundance",
                  "Ecological > Plants > Mortality",
                  "Ecological > Epiphytes > Community composition",
                  "Ecological > Epiphytes > Productivity/biomass",
                  "Ecological > Microbial > Abundance",
                  "Ecological > Microbial > Antibiotic resistance",
                  "Ecological > Microbial > Community composition",
                  "Ecological > Microbial > Functional diversity",
                  "Ecological > Microbial > Productivity/biomass",
                  "Ecological > Microbial > Taxonomic/genetic diversity",
                  "Ecological > Pathogens > Other",
                  "Ecological > Pathogens > Sea lice",
                  "Ecological > Plankton > Abundance",
                  "Ecological > Plankton > Community composition",
                  "Ecological > Plankton > Health/physiology",
                  "Ecological > Plankton > Productivity/biomass",
                  "Ecological > Benthos > Abundance",
                  "Ecological > Benthos > Community composition",
                  "Ecological > Benthos > Functional diversity",
                  "Ecological > Benthos > Health/physiology",
                  "Ecological > Benthos > Mortality",
                  "Ecological > Benthos > Productivity/biomass",
                  "Ecological > Benthos > Taxonomic/genetic diversity",
                  "Ecological > Benthos > Trophic structure",
                  "Ecological > Gastropod > Community composition",
                  "Ecological > Gastropod > Health/physiology",
                  "Ecological > Crustacea > Abundance",
                  "Ecological > Crustacea > Community composition",
                  "Ecological > Crustacea > Health/physiology",
                  "Ecological > Crustacea > Mortality",
                  "Ecological > Wild fish > Abundance",
                  "Ecological > Wild fish > Behaviour",
                  "Ecological > Wild fish > Community composition",
                  "Ecological > Wild fish > Health/physiology",
                  "Ecological > Wild fish > Interference from escaped fish",
                  "Ecological > Wild fish > Mortality",
                  "Ecological > Wild fish > Productivity/biomass",
                  "Ecological > Wild fish > Reproduction",
                  "Ecological > Wild fish > Taxonomic/genetic diversity",
                  "Ecological > Birds > Abundance",
                  "Ecological > Birds > Community composition",
                  "Ecological > Marine mammals > Behaviour"))
# set palette
species_cols <- c(
  "Atlantic cod (Gadus morhua)" = "#2c454a",
  "Gilthead sea bream (Sparus aurata)" = "#6b8c92",
  "Sea bass (Dicentrus labrax)" = "#dee6e7",
  "Chinook salmon (Oncorhynchus tshawytscha)" = "#f2d9cd",
  "Chum salmon (Oncorhynchus keta)" = "#e5b49c",
  "Coho salmon (Oncorhynchus kisutch)" = "#f7a382",
  "Pink salmon (Oncorhynchus gorbuscha)" = "#f5825e",
  "Atlantic salmon (Salmo salar)" = "#e55634",
  "Salmon (unspecified)" = "#a95c35"
)
# calculate salmon:other ratio
species_group <- separate_rows(data, Study.animal, sep = ", ")
species_group_count <- count(species_group, Study.animal)
salmon_other_ratio <- (as.integer(subset(species_group_count, Study.animal=="Salmon")[,2]))/sum(species_group_count$n)
round(salmon_other_ratio, 2)
# calculate salmon:other ratio for each impact category
impact_data <- count(impactcatspecies, Impact.category)
speciesimpact_group <- separate_rows(data, Impact.category, Study.animal, sep = ", ")
salmon_ratio_dat <- data.frame(impact=NULL, ratio=NULL)
for (i in 1:length(impact_data$Impact.category)){
  newdat <- subset(speciesimpact_group, Impact.category==impact_data$Impact.category[i])
  countdat <- count(newdat, Study.animal)
  salmon_other_ratio_new <- (as.integer(subset(countdat, Study.animal=="Salmon")[,2]))/sum(countdat$n)
  salmon_ratio_dat <- rbind(salmon_ratio_dat, data.frame(impact=impact_data$Impact.category[i], ratio=salmon_other_ratio_new))
}
salmon_ratio_dat$ratio <- as.numeric(gsub('1', NA, salmon_ratio_dat$ratio))
# save plot
jpeg(file="outputs/figures/figure9.jpg",
     width=30,
     height=30,
     units="cm",
     res=300)
ggplot(impactcatspecies_count, aes(x=n, y = Impact.category, fill = Study.species)) +
  geom_bar(position='stack', stat='identity') +
  scale_y_discrete(limits=rev) +
  ylab("Impact category") +
  xlab("Outcome count") +
  guides(fill = guide_legend(title = "Study species")) +
  theme_minimal() +
  theme(legend.text = element_markdown()) +
  scale_fill_manual(
    values = species_cols,
    labels = function(x) {
      x %>%
        gsub("\\(", "\\*\\(", .) %>%
        gsub("\\)", ")\\*", .) %>%
        gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
    }) 
dev.off()
#### close ####

### species and impacts ####
species <- separate_rows(data, Study.species, sep = ", ")
speciesimpacts <- separate_rows(species, Impact.type, sep = ", ")
# set factor ordering
speciesimpacts$Study.species <- speciesimpacts$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Atlantic salmon (Salmo salar)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Pink salmon (Oncorhynchus gorbuscha)",
                  "Salmon (unspecified)"))
# count species
speciesimpacts_count <- count(speciesimpacts, Study.species, Impact.type)
speciesimpacts_count <- speciesimpacts_count[complete.cases(speciesimpacts_count), ]
speciesimpacts_count <- subset(speciesimpacts_count, Impact.type!="")
speciesimpacts_count <- speciesimpacts_count[with(speciesimpacts_count, order(-n)), ]
write.csv(speciesimpacts_count, "outputs/data/speciesimpacts_count.csv", row.names = FALSE)

#### close ####

#### country and impact type ####
country <- data
country$Study.country <- gsub("United Kingdom of Great Britain and Northern Ireland \\(the\\)", "United Kingdom", country$Study.country)
country$Study.country <- gsub("United States of America \\(the\\)", "United States of America", country$Study.country)
country <- separate_rows(country, Study.country, sep = ", ")
impact_country <- separate_rows(country, Impact.category, sep = ", ")
#country$Impact.category <- str_match(country$Impact.category, " \\> \\s*(.*?)\\s* \\> ")[,2]
impact_country$Impact.category <- str_extract(impact_country$Impact.category, "(?<=\\> ).*")
impact_country$Impact.category <- sub(" >.*$", "", impact_country$Impact.category)
# set factor levels
impact_country$Impact.category <- impact_country$Impact.category %>%
  as.factor() %>%
  factor(levels=c("Plants",
                  "Epiphytes",
                  "Microbial",
                  "Pathogens",
                  "Plankton",
                  "Benthos",
                  "Gastropod",
                  "Crustacea",
                  "Wild fish",
                  "Birds",
                  "Marine mammals",
                  "Attitudes",
                  "Cultural practices",
                  "Employment",
                  "Inequality",
                  "Land and resource access",
                  "Local economy",
                  "Poverty",
                  "Traditional livelihoods",
                  "Well-being"))
impact_country$Study.country <- impact_country$Study.country %>%
  as.factor() %>%
  factor(levels=c("Morocco", 
                  "Japan",
                  "Australia",  "New Zealand", 
                  "Croatia", "Cyprus", "Denmark", "France", "Greece", "Ireland", "Italy", "Norway", "Portugal", "Slovenia", "Spain", "Turkey", "United Kingdom", 
                  "Europe", 
                  "Canada", "United States of America",
                  "North America", 
                  "Chile", "Argentina", 
                  "Israel"))
# count species
impact_country_count <- count(impact_country, Study.country, Impact.category)
impact_country_count <- impact_country_count[complete.cases(impact_country_count), ]
impact_country_count <- subset(impact_country_count, Study.country!="")
impact_country_count <- subset(impact_country_count, Impact.category!="")
# set factor ordering
impact_country_count$Impact.category <- as.factor(impact_country_count$Impact.category)
# save plot
jpeg(file="outputs/figures/figure10.jpg",
     width=25,
     height=20,
     units="cm",
     res=300)
ggplot(impact_country_count, aes(Study.country, Impact.category, fill= n)) + 
  geom_tile() +
  geom_text(label=impact_country_count$n, size=3) +
  guides(fill = guide_legend(title = "Outcome count", reverse = TRUE)) +
  xlab("Country") +
  ylab("Impacted system") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0),
        legend.position="bottom",
        plot.margin = margin(, 3, , , "cm")) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) +
  scale_y_discrete(limits=rev) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(0.6,0.6,9.4,9.4)), aes(x, y), fill = "#a8bdbe", alpha=0.6, size=1.5) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(9.6,9.6,20.4,20.4)), aes(x, y), fill = "#e2b8a2", alpha=0.6, size=1.5) 
dev.off()

#### close ####

#### exposure pathway and species ####
# separate study species
exposure <- separate_rows(data, Exposure.pathway, sep = ", ")
exposurespecies <- separate_rows(exposure, Study.species, sep = ", ")
# combine chemical pollution
exposurespecies$Exposure.pathway <- sub(" \\(.*", "", exposurespecies$Exposure.pathway)
# count exposures
exposurespecies_count <- count(exposurespecies, Exposure.pathway, Study.species)
# remove blank rows
exposurespecies_count <- subset(exposurespecies_count, Exposure.pathway!="")
exposurespecies_count <- subset(exposurespecies_count, Study.species!="")
# set factor levels
exposurespecies_count$Exposure.pathway <- as.factor(exposurespecies_count$Exposure.pathway)
exposurespecies_count$Study.species <- exposurespecies_count$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Atlantic salmon (Salmo salar)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Pink salmon (Oncorhynchus gorbuscha)",
                  "Salmon (unspecified)"))
# save plot
jpeg(file="outputs/figures/figure11.jpg",
     width=25,
     height=15,
     units="cm",
     res=300)
ggplot(exposurespecies_count, aes(Exposure.pathway, Study.species, fill= n)) + 
  geom_tile() +
  geom_text(label=exposurespecies_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  ylab("Study species") +
  xlab("Exposure pathway") +
  theme_light() +
  theme(axis.text.y = element_markdown()) +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 
dev.off()

#### close ####

#### study design and impact category ####
impactcat <- separate_rows(data, Impact.category, sep = ", ")
# separate out mid-level impact coding
#impactcat <- cbind(impactcat, str_split_fixed(impactcat$Impact.category, " \\> ", 3))
#colnames(impactcat)[colnames(impactcat) == '1'] <- 'impact_broad'
#colnames(impactcat)[colnames(impactcat) == '2'] <- 'impact_mid'
#colnames(impactcat)[colnames(impactcat) == '3'] <- 'impact_fine'
impactcat$Impact.category <- str_extract(impactcat$Impact.category, "(?<=\\> ).*")
impactcat$Impact.category <- sub(" >.*$", "", impactcat$Impact.category)
# need to replace values that contain a comma with "Multiple" and then detail look in second plot
impactcat$Study.design[grep(",", impactcat$Study.design)] <- "Multiple"
# count impact category
impactcatstudydesign_count <- count(impactcat, Impact.category, Study.design)
#impactcatstudydesign_count <- impactcatstudydesign_count[!(is.na(impactcatstudydesign_count$Impact.category) | impactcatspecies_count$Impact.category==""), ]
# set factor ordering
impactcatstudydesign_count$Study.design <- impactcatstudydesign_count$Study.design %>%
  as.factor() %>%
  factor(levels=c("BA",
                  "Time-series",
                  "CI",
                  "BACI",
                  "RCT",
                  "Modelling",
                  "Qualitative",
                  "Multiple"))
impactcatstudydesign_count$Impact.category <- impactcatstudydesign_count$Impact.category %>%
  as.factor() %>%
  factor(levels=c("Plants",
                  "Epiphytes",
                  "Microbial",
                  "Pathogens",
                  "Plankton",
                  "Benthos",
                  "Gastropod",
                  "Crustacea",
                  "Wild fish",
                  "Birds",
                  "Marine mammals",
                  "Attitudes",
                  "Cultural practices",
                  "Employment",
                  "Inequality",
                  "Land and resource access",
                  "Local economy",
                  "Poverty",
                  "Traditional livelihoods",
                  "Well-being"))
impactcatstudydesign_count <- arrange(impactcatstudydesign_count, Study.design)
# plot
jpeg(file="outputs/figures/figure13.jpg",
     width=25,
     height=15,
     units="cm",
     res=300)
ggplot(impactcatstudydesign_count, aes(Impact.category, Study.design, fill= n)) + 
  geom_tile() +
  geom_text(label=impactcatstudydesign_count$n, size=3) +
  guides(fill = guide_legend(title = "Outcome count", reverse = TRUE)) +
  ylab("Study design") +
  xlab("Impacted system") +
  theme_light() +
  scale_y_discrete(limits = rev) +
  theme(axis.text.y = element_markdown(),
        axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) +
  geom_shape(data = data.frame(y=c(-0.1,0.1,0.1,-0.1), x=c(0.6,0.6,11.4,11.4)), aes(x, y), fill = "#e2b8a2", alpha=0.6, size=1.5) +
  geom_shape(data = data.frame(y=c(-0.1,0.1,0.1,-0.1), x=c(11.6,11.6,20.4,20.4)), aes(x, y), fill = "#a8bdbe", alpha=0.6, size=1.5) +
  coord_equal(ratio = 1) 
dev.off()

#### close ####

#### funder type and country ####
# separate funder and countries
funder <- separate_rows(data, Funding.body, sep = ", ")
fundercountry <- separate_rows(funder, Study.country, sep = ", ")
fundercountry$Study.country <- gsub("United Kingdom of Great Britain and Northern Ireland \\(the\\)", "United Kingdom", fundercountry$Study.country)
fundercountry$Study.country <- gsub("United States of America \\(the\\)", "United States of America", fundercountry$Study.country)
# count impact category
fundercountry_count <- count(fundercountry, Study.country, Funding.body)
fundercountry_count <- fundercountry_count[complete.cases(fundercountry_count), ]
fundercountry_count <- fundercountry_count[fundercountry_count$Study.country!="?", ]
fundercountry_count <- fundercountry_count[!(is.na(fundercountry_count$Study.country) | fundercountry_count$Study.country==""), ]
# set factor ordering
# set factor ordering
fundercountry_count$Funding.body <- fundercountry_count$Funding.body %>%
  as.factor() %>%
  factor(levels=c("Government",
                  "Research institute",               
                  "International body",
                  "NGO",
                  "Industry",
                  "Not funded",
                  "Not reported"))
fundercountry_count$Study.country <- fundercountry_count$Study.country %>%
  as.factor() %>%
  factor(levels=c("Morocco", 
                  "Japan",
                  "Australia",  "New Zealand", 
                  "Croatia", "Cyprus", "Denmark", "France", "Greece", "Ireland", "Italy", "Norway", "Portugal", "Slovenia", "Spain", "Turkey", "United Kingdom", 
                  "Europe", 
                  "Canada", "United States of America",
                  "North America", 
                  "Chile", "Argentina", 
                  "Israel"))
# plot
jpeg(file="outputs/figures/figure15.jpg",
     width=15,
     height=30,
     units="cm",
     res=300)
ggplot(fundercountry_count, aes(Funding.body, Study.country, fill= n)) + 
  geom_tile() +
  geom_text(label=fundercountry_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  ylab("Study country") +
  xlab("Funder type") +
  theme_light() +
  theme(axis.text.y = element_markdown()) +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 
dev.off()

#### close ####

#### species and funder type ####
species <- separate_rows(data, Study.species, sep = ", ")
# count species
species_funder <- separate_rows(species, Funding.body, sep = ", ")
# count species
species_funder_count <- count(species_funder, Study.species, Funding.body)
species_funder_count <- species_funder_count[complete.cases(species_funder_count), ]
species_funder_count <- subset(species_funder_count, Study.species!="")
species_funder_count <- subset(species_funder_count, Funding.body!="")
# set factor ordering
# set factor ordering
species_funder_count$Funding.body <- species_funder_count$Funding.body %>%
  as.factor() %>%
  factor(levels=c("Government",
                  "Research institute",               
                  "International body",
                  "NGO",
                  "Industry",
                  "Not funded",
                  "Not reported"))
species_funder_count$Study.species <- species_funder_count$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Pink salmon (Oncorhynchus gorbuscha)",
                  "Atlantic salmon (Salmo salar)",
                  "Salmon (unspecified)"))
# set palette
species_cols <- c(
  "Atlantic cod (Gadus morhua)" = "#2c454a",
  "Gilthead sea bream (Sparus aurata)" = "#6b8c92",
  "Sea bass (Dicentrus labrax)" = "#dee6e7",
  "Chinook salmon (Oncorhynchus tshawytscha)" = "#f2d9cd",
  "Chum salmon (Oncorhynchus keta)" = "#e5b49c",
  "Coho salmon (Oncorhynchus kisutch)" = "#f7a382",
  "Pink salmon (Oncorhynchus gorbuscha)" = "#f5825e",
  "Atlantic salmon (Salmo salar)" = "#e55634",
  "Salmon (unspecified)" = "#a95c35"
)
# plot
jpeg(file="outputs/figures/figure16.jpg",
     width=20,
     height=15,
     units="cm",
     res=300)
ggplot(species_funder_count, aes(Funding.body, Study.species, fill= n)) + 
  geom_tile() +
  geom_text(label=species_funder_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  ylab("Study species") +
  xlab("Funder type") +
  theme_light() +
  theme(axis.text.y = element_markdown()) +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 
dev.off()

#### close ####

#### funder type and impact category ####
impactcat <- separate_rows(data, Impact.category, sep = ", ")
#impactcat <- cbind(impactcat, str_split_fixed(impactcat$Impact.category, " \\> ", 3))
#colnames(impactcat)[colnames(impactcat) == '1'] <- 'impact_broad'
#colnames(impactcat)[colnames(impactcat) == '2'] <- 'impact_mid'
#colnames(impactcat)[colnames(impactcat) == '3'] <- 'impact_fine'
impactcat$Impact.category <- str_extract(impactcat$Impact.category, "(?<=\\> ).*")
impactcat$Impact.category <- sub(" >.*$", "", impactcat$Impact.category)
# separate species
impactcatfunder <- separate_rows(impactcat, Funding.body, sep = ", ")
# count impact category
impactcatfunder_count <- count(impactcatfunder, Impact.category, Funding.body)
impactcatfunder_count <- impactcatfunder_count[complete.cases(impactcatfunder_count), ]
impactcatfunder_count <- impactcatfunder_count[impactcatfunder_count$Impact.category!="?", ]
impactcatfunder_count <- impactcatfunder_count[!(is.na(impactcatfunder_count$Impact.category) | impactcatfunder_count$Impact.category==""), ]
# set factor ordering
impactcatfunder_count$Funding.body <- impactcatfunder_count$Funding.body %>%
  as.factor() %>%
  factor(levels=c("Government",
                  "Research institute",               
                  "International body",
                  "NGO",
                  "Industry",
                  "Not funded",
                  "Not reported"))
impactcatfunder_count$Impact.category <- impactcatfunder_count$Impact.category %>%
  as.factor() %>%
  factor(levels=c("Plants",
                  "Epiphytes",
                  "Microbial",
                  "Pathogens",
                  "Plankton",
                  "Benthos",
                  "Gastropod",
                  "Crustacea",
                  "Wild fish",
                  "Birds",
                  "Marine mammals",
                  "Attitudes",
                  "Cultural practices",
                  "Employment",
                  "Inequality",
                  "Land and resource access",
                  "Local economy",
                  "Poverty",
                  "Traditional livelihoods",
                  "Well-being"))
# plot
jpeg(file="outputs/figures/figure17.jpg",
     width=15,
     height=25,
     units="cm",
     res=300)
ggplot(impactcatfunder_count, aes(Funding.body, Impact.category, fill= n)) + 
  geom_tile() +
  geom_text(label=impactcatfunder_count$n, size=3) +
  guides(fill = guide_legend(title = "Outcome count", reverse = TRUE)) +
  ylab("Impacted system") +
  xlab("Funder type") +
  theme_light() +
  theme(axis.text.y = element_markdown()) +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(0.6,0.6,9.4,9.4)), aes(x, y), fill = "#a8bdbe", alpha=0.6, size=1.5) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(9.6,9.6,20.4,20.4)), aes(x, y), fill = "#e2b8a2", alpha=0.6, size=1.5) 
dev.off()

#### close ####

#### exposure pathway and funder ####
# separate study species
exposure <- separate_rows(data, Exposure.pathway, sep = ", ")
exposurefunder <- separate_rows(exposure, Funding.body, sep = ", ")
# combine chemical pollution
exposurefunder$Exposure.pathway <- sub(" \\(.*", "", exposurefunder$Exposure.pathway)
# count exposures
exposurefunder_count <- count(exposurefunder, Exposure.pathway, Funding.body)
# remove blank rows
exposurefunder_count <- subset(exposurefunder_count, Exposure.pathway!="")
exposurefunder_count <- subset(exposurefunder_count, Funding.body!="")
# set factor levels
exposurefunder_count$Exposure.pathway <- as.factor(exposurefunder_count$Exposure.pathway)
exposurefunder_count$Funding.body <- exposurefunder_count$Funding.body %>%
  as.factor() %>%
  factor(levels=c("Government",
                  "Research institute",
                  "International body",
                  "NGO",
                  "Industry",
                  "Not funded",
                  "Not reported"))
# plot
jpeg(file="outputs/figures/figure18.jpg",
     width=15,
     height=15,
     units="cm",
     res=300)
ggplot(exposurefunder_count, aes(Funding.body, Exposure.pathway, fill= n)) + 
  geom_tile() +
  geom_text(label=exposurefunder_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  xlab("Funding body") +
  ylab("Exposure pathway") +
  theme_light() +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 
dev.off()

#### close ####


#### exposure pathway and mid-level impact category ####
# separate study species
exposure <- separate_rows(data, Exposure.pathway, sep = ", ")
exposureimpact <- separate_rows(exposure, Impact.category, sep = ", ")
#exposureimpact$Impact.category <- str_match(exposureimpact$Impact.category, " \\> \\s*(.*?)\\s* \\> ")[,2]
exposureimpact$Impact.category <- str_extract(exposureimpact$Impact.category, "(?<=\\> ).*")
exposureimpact$Impact.category <- sub(" >.*$", "", exposureimpact$Impact.category)
# combine chemical pollution
exposureimpact$Exposure.pathway <- sub(" \\(.*", "", exposureimpact$Exposure.pathway)
# count exposures
exposureimpact_count <- count(exposureimpact, Exposure.pathway, Impact.category)
# remove blank rows
exposureimpact_count <- subset(exposureimpact_count, Exposure.pathway!="")
exposureimpact_count <- subset(exposureimpact_count, Impact.category!="")
# set factor levels
exposureimpact_count$Exposure.pathway <- as.factor(exposureimpact_count$Exposure.pathway)
# set factor levels
exposureimpact_count$Impact.category <- exposureimpact_count$Impact.category %>%
  as.factor() %>%
  factor(levels=c("Plants",
                  "Epiphytes",
                  "Microbial",
                  "Pathogens",
                  "Plankton",
                  "Benthos",
                  "Gastropod",
                  "Crustacea",
                  "Wild fish",
                  "Birds",
                  "Marine mammals",
                  "Attitudes",
                  "Cultural practices",
                  "Employment",
                  "Inequality",
                  "Land and resource access",
                  "Local economy",
                  "Poverty",
                  "Traditional livelihoods",
                  "Well-being"))
# save plot
jpeg(file="outputs/figures/figure12.jpg",
     width=25,
     height=20,
     units="cm",
     res=300)
ggplot(exposureimpact_count, aes(Exposure.pathway, Impact.category, fill= n)) + 
  geom_tile() +
  geom_text(label=exposureimpact_count$n, size=3) +
  guides(fill = guide_legend(title = "Outcome count", reverse = TRUE)) +
  ylab("Impacted system") +
  xlab("Exposure pathway") +
  theme_light() +
  theme(axis.text.y = element_markdown()) +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1)  +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(0.6,0.6,9.4,9.4)), aes(x, y), fill = "#a8bdbe", alpha=0.6, size=1.5) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(9.6,9.6,20.4,20.4)), aes(x, y), fill = "#e2b8a2", alpha=0.6, size=1.5) 
dev.off()

#### close ####

#### study design vs production #####
# separate study species
productionstudydesign <- separate_rows(data, Production.stage, sep = ", ")
# need to replace values that contain a comma with "Multiple" and then detail look in second plot
productionstudydesign$Study.design[grep(",", productionstudydesign$Study.design)] <- "Multiple"
# count species
productionstudydesign_count <- count(productionstudydesign, Production.stage, Study.design)
productionstudydesign_count <- productionstudydesign_count[complete.cases(productionstudydesign_count), ]
productionstudydesign_count <- subset(productionstudydesign_count, Production.stage!="")
productionstudydesign_count <- subset(productionstudydesign_count, Study.design!="")
productionstudydesign_count <- productionstudydesign_count[with(productionstudydesign_count, order(-n)), ]
#write.csv(productionstudydesign_count, "outputs/data/productionstudydesign_count.csv", row.names = FALSE)
# set factor ordering
productionstudydesign_count$Study.design <- productionstudydesign_count$Study.design %>%
  as.factor() %>%
  factor(levels=c("BA",
                  "Time-series",
                  "CI",
                  "BACI",
                  "RCT",
                  "Modelling",
                  "Qualitative",
                  "Multiple"))
productionstudydesign_count <- arrange(productionstudydesign_count, Study.design)
productionstudydesign_count$Production.stage <- productionstudydesign_count$Production.stage %>%
  as.factor() %>%
  factor(levels=c("Feed",
                  "Roe",
                  "Fry",
                  "Smolt",
                  "Adult",
                  "Processing",
                  "Not stated"))
# plot
jpeg(file="outputs/figures/productionstudydesign_plot.jpg",
     width=15,
     height=15,
     units="cm",
     res=300)
ggplot(productionstudydesign_count, aes(Production.stage, Study.design, fill= n)) + 
  geom_tile() +
  geom_text(label=productionstudydesign_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  ylab("Study design") +
  xlab("Production stage") +
  theme_light() +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.y = element_markdown(),
        axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 
dev.off()

#### close #####

#### study design vs impact type #####
# separate study species
studydesignimpacts <- data
# need to replace values that contain a comma with "Multiple" and then detail look in second plot
studydesignimpacts$Study.design[grep(",", studydesignimpacts$Study.design)] <- "Multiple"
# tidy labels
studydesignimpacts$Impact.type <- gsub("Ecological, Social", "Both", studydesignimpacts$Impact.type)
studydesignimpacts$Impact.type <- gsub("Social, Ecological", "Both", studydesignimpacts$Impact.type)
# count species
studydesignimpacts_count <- count(studydesignimpacts, Impact.type, Study.design)
studydesignimpacts_count <- studydesignimpacts_count[complete.cases(studydesignimpacts_count), ]
studydesignimpacts_count <- subset(studydesignimpacts_count, Impact.type!="")
studydesignimpacts_count <- subset(studydesignimpacts_count, Study.design!="")
studydesignimpacts_count <- studydesignimpacts_count[with(studydesignimpacts_count, order(-n)), ]
#write.csv(productionstudydesign_count, "outputs/data/productionstudydesign_count.csv", row.names = FALSE)
# set factor ordering
studydesignimpacts_count$Study.design <- studydesignimpacts_count$Study.design %>%
  as.factor() %>%
  factor(levels=c("BA",
                  "Time-series",
                  "CI",
                  "BACI",
                  "RCT",
                  "Modelling",
                  "Qualitative",
                  "Multiple"))
studydesignimpacts_count <- arrange(studydesignimpacts_count, Study.design)
studydesignimpacts_count$Impact.type <- studydesignimpacts_count$Impact.type %>%
  as.factor() %>%
  factor(levels=c("Ecological",
                  "Social",
                  "Both"))
# plot
ggplot(studydesignimpacts_count, aes(Impact.type, Study.design, fill= n)) + 
  geom_tile() +
  geom_text(label=studydesignimpacts_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  ylab("Study design") +
  xlab("Impact type") +
  theme_light() +
  scale_y_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.y = element_markdown(),
        axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) 

#### close #####

#### species and impact type ####
species <- separate_rows(data, Study.species, sep = ", ")
# count species
species_impact <- separate_rows(species, Impact.category, sep = ", ")
species_impact$Impact.category <- str_extract(species_impact$Impact.category, "(?<=\\> ).*")
species_impact$Impact.category <- sub(" >.*$", "", species_impact$Impact.category)
# count species
species_impact_count <- count(species_impact, Study.species, Impact.category)
species_impact_count <- species_impact_count[complete.cases(species_impact_count), ]
species_impact_count <- subset(species_impact_count, Study.species!="")
species_impact_count <- subset(species_impact_count, Impact.category!="")
# set factor ordering
# set factor ordering
species_impact_count$Impact.category <- as.factor(species_impact_count$Impact.category)
species_impact_count$Study.species <- species_impact_count$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  "Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  "Pink salmon (Oncorhynchus gorbuscha)",
                  "Atlantic salmon (Salmo salar)",
                  "Salmon (unspecified)"))
species_impact_count$Impact.category <- species_impact_count$Impact.category %>%
  as.factor() %>%
  factor(levels=c("Pathogens", 
                  "Microbial",
                  "Benthos", 
                  "Epibenthos", 
                  "Crustacea", 
                  "Gastropoda", 
                  "Plankton",
                  "Plants",  
                  "Epiphytes", 
                  "Wild fish", 
                  "Birds",   
                  "Marine mammals",
                  "Attitudes",
                  "Cultural practices",
                  "Employment", 
                  "Inequality", 
                  "Land and resource access",
                  "Local economy", 
                  "Traditional livelihoods",
                  "Well-being"))
# set palette
species_cols <- c(
  "Atlantic cod (Gadus morhua)" = "#2c454a",
  "Gilthead sea bream (Sparus aurata)" = "#6b8c92",
  "Sea bass (Dicentrus labrax)" = "#dee6e7",
  "Chinook salmon (Oncorhynchus tshawytscha)" = "#f2d9cd",
  "Chum salmon (Oncorhynchus keta)" = "#e5b49c",
  "Coho salmon (Oncorhynchus kisutch)" = "#f7a382",
  "Pink salmon (Oncorhynchus gorbuscha)" = "#f5825e",
  "Atlantic salmon (Salmo salar)" = "#e55634",
  "Salmon (unspecified)" = "#a95c35"
)
jpeg(file="outputs/figures/figure9.jpg",
     width=20,
     height=25,
     units="cm",
     res=300)
ggplot(species_impact_count, aes(Study.species, Impact.category, fill= n)) + 
  geom_tile() +
  geom_text(label=species_impact_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  xlab("Study species") +
  ylab("Impacted system") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_x_discrete(labels = function(x) {
    x %>%
      gsub("\\(", "\\*\\(", .) %>%
      gsub("\\)", ")\\*", .) %>%
      gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
  }, limits = rev) +
  theme(axis.text.x = element_markdown(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) +
  scale_y_discrete(limits=rev) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(0.6,0.6,8.4,8.4)), aes(x, y), fill = "#a8bdbe", alpha=0.6, size=1.5) +
  geom_shape(data = data.frame(x=c(-0.1,0.1,0.1,-0.1), y=c(8.6,8.6,20.4,20.4)), aes(x, y), fill = "#e2b8a2", alpha=0.6, size=1.5) 
dev.off()

#### close ####

#### farming system and impact type ####
farming <- separate_rows(data, Farming.system.coding, sep = ", ")
farming_impact <- separate_rows(farming, Impact.category, sep = ", ")
#farming_impact$Impact.category <- str_match(farming_impact$Impact.category, " \\> \\s*(.*?)\\s* \\> ")[,2]
farming_impact$Impact.category <- str_extract(farming_impact$Impact.category, "(?<=\\> ).*")
farming_impact$Impact.category <- sub(" >.*$", "", farming_impact$Impact.category)
# tidy to remove hyphens
farming_impact$Farming.system.coding <- gsub("-", " ", farming_impact$Farming.system.coding)
# count species
farming_impact_count <- count(farming_impact, Farming.system.coding, Impact.category)
farming_impact_count <- farming_impact_count[complete.cases(farming_impact_count), ]
farming_impact_count <- subset(farming_impact_count, Farming.system.coding!="")
farming_impact_count <- subset(farming_impact_count, Impact.category!="")
# set factor ordering
farming_impact_count$Impact.category <- as.factor(farming_impact_count$Impact.category)
# set factor ordering
farming_impact_count$Farming.system.coding <- farming_impact_count$Farming.system.coding %>%
  as.factor() %>%
  factor(levels=c("Freshwater hatcheries",
                  "Offshore pens",
                  "Semi closed pens",
                  "Large earthen ponds",
                  "Processing plants",
                  "Integrated Multi Trophic Aquaculture (IMTA)",
                  "Multi Purpose Platforms (MPPs)",
                  "Recirculating Aquaculture System (RAS)"))
farming_impact_count <- arrange(farming_impact_count, Farming.system.coding)
# save plot
jpeg(file="outputs/figures/farming_impact_plot.jpg",
     width=20,
     height=25,
     units="cm",
     res=300)
ggplot(farming_impact_count, aes(Farming.system.coding, Impact.category, fill= n)) + 
  geom_tile() +
  geom_text(label=farming_impact_count$n, size=3) +
  guides(fill = guide_legend(title = "Study count", reverse = TRUE)) +
  xlab("Farming system") +
  ylab("Impact type") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 340, vjust = 1, hjust=0)) +
  scale_fill_gradient2(high="#f5825e") +
  coord_equal(ratio = 1) +
  scale_y_discrete(limits=rev)
dev.off()

#### close ####

