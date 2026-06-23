library(tidyverse)
library(ggtext)
#devtools::install_github("thomasp85/patchwork")
library(patchwork)
library(grid) # legend extraction
library(gridExtra) # legend extraction
library(taylor) # colour palettes

# load data
data <- read.csv('data/data.csv')
#remove excludes
data <- subset(data, include.exclude=="include")
count(data, include.exclude)

# set overall colour palette limits
my_pal <- color_palette(c("#2c454a", "#577c84", "#a8bdbe", "#e2b8a2", "#ff9d78", "#e55634"))


#### publication year #### 
#(figure 3)
# create year column
substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}
data$year <- as.integer(substrRight(data$Author.year, 4))
# count year
year_count <- count(data, year)
# plot
year_plot <- ggplot(year_count,
                       aes(y = n, x = year)
) +
  geom_bar(stat = "identity", fill="#e2b8a2", color="#577c84") +
  theme_classic() +
  ylab("Study count") +
  xlab("Year") + 
  scale_x_continuous(breaks = seq(0, 2025, by = 5))
# save plot
jpeg(file="outputs/figures/figure3.jpg",
     width=30,
     height=15,
     units="cm",
     res=300)
year_plot
dev.off()
#### close ####

#### study type ####
# separate study species
#studytype <- separate_rows(data, Study.type, sep = ", ")
# tidy labels
studytype <- data
studytype$Study.type <- gsub("Observational, Experimental", "Experimental and observational", studytype$Study.type)
studytype$Study.type <- gsub("Experimental, Observational", "Experimental and observational", studytype$Study.type)
studytype$Study.type <- gsub("Experimental, Modelling", "Experimental and modelling", studytype$Study.type)
studytype$Study.type <- gsub("Modelling, Observational", "Observational and modelling", studytype$Study.type)
studytype$Study.type <- gsub("Observational, Modelling", "Observational and modelling", studytype$Study.type)
# count species
studytype_count <- count(studytype, Study.type)
# set factor ordering
studytype_count$Study.type <- studytype_count$Study.type %>%
  as.factor() %>%
  factor(levels=c("Experimental",
                  "Observational",
                  "Modelling",
                  "Experimental and modelling",
                  "Experimental and observational",
                  "Observational and modelling"))
studytype_count <- arrange(studytype_count, Study.type)
# set palette
n_col <- length(levels(studytype_count$Study.type))
palette <- color_palette(my_pal, n = n_col)
studytype_count <- mutate(studytype_count, palette = as.vector(palette))
# stacked bar plot
studytype_plot <- ggplot(studytype_count,
                         aes(fill = Study.type, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = studytype_count$palette) +
  ylab("Study count") 
studytype_plot_0 <- studytype_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

studytype_plot1 <- studytype_plot +
  scale_fill_manual(
    values = studytype_count$palette[1:3],
    limits=c("Experimental",
             "Observational",
             "Modelling")
  ) +
  guides(fill = guide_legend(title = "Article study types"))

studytype_plot2 <- studytype_plot +
  scale_fill_manual(
    values = studytype_count$palette[4:6],
    limits=c("Experimental and modelling",
             "Experimental and observational",
             "Observational and modelling")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

studytype_legend1 <- g_legend(studytype_plot1) # extract legend
studytype_legend2 <- g_legend(studytype_plot2) # extract legend
studytype_plots <- grid.arrange(studytype_plot_0, studytype_legend1, studytype_legend2, ncol=3)

#### close ####

#### study design ####
# separate study species
#studydesign <- separate_rows(data, Study.design, sep = ", ")
# tidy labels
studydesign <- data
# need to replace values that contain a comma with "Multiple" and then detail look in second plot
studydesign$Study.design[grep(",", studydesign$Study.design)] <- "Multiple"
# count species
studydesign_count <- count(studydesign, Study.design)
# set factor ordering
studydesign_count$Study.design <- studydesign_count$Study.design %>%
  as.factor() %>%
  factor(levels=c("BA",
                  "Time-series",
                  "CI",
                  "BACI",
                  "RCT",
                  "Modelling",
                  "Qualitative",
                  "Multiple"))
studydesign_count <- arrange(studydesign_count, Study.design)
# set palette
n_col <- length(levels(studydesign_count$Study.design))
palette <- color_palette(my_pal, n = n_col)
studydesign_count <- mutate(studydesign_count, palette = as.vector(palette))
# stacked bar plot
studydesign_plot <- ggplot(studydesign_count,
                           aes(fill = Study.design, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = studydesign_count$palette) +
  ylab("Study count") 
studydesign_plot_0 <- studydesign_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

studydesign_plot1 <- studydesign_plot +
  scale_fill_manual(
    values = studydesign_count$palette[1:4],
    limits=c("BA",
             "Time-series",
             "CI",
             "BACI")
  ) +
  guides(fill = guide_legend(title = "Study design"))

studydesign_plot2 <- studydesign_plot +
  scale_fill_manual(
    values = studydesign_count$palette[5:8],
    limits=c("RCT",
             "Modelling",
             "Qualitative",
             "Multiple")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

studydesign_legend1 <- g_legend(studydesign_plot1) # extract legend
studydesign_legend2 <- g_legend(studydesign_plot2) # extract legend
studydesign_plots <- grid.arrange(studydesign_plot_0, studydesign_legend1, studydesign_legend2, ncol=3)

#### close ####

#### impact type ####
# separate study species
#studytype <- separate_rows(data, Study.type, sep = ", ")
impacttype <- data
# tidy labels
impacttype$Impact.type <- gsub("Ecological, Social", "Both", impacttype$Impact.type)
impacttype$Impact.type <- gsub("Social, Ecological", "Both", impacttype$Impact.type)
# count species
impacttype_count <- count(impacttype, Impact.type)
# set factor ordering
impacttype_count$Impact.type <- impacttype_count$Impact.type %>%
  as.factor() %>%
  factor(levels=c("Ecological",
                  "Social",
                  "Both"))
impacttype_count <- arrange(impacttype_count, Impact.type)
# set palette
n_col <- length(levels(impacttype_count$Impact.type))
palette <- color_palette(my_pal, n = n_col)
impacttype_count <- mutate(impacttype_count, palette = as.vector(palette))
# stacked bar plot
impacttype_plot <- ggplot(impacttype_count,
                          aes(fill = Impact.type, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = impacttype_count$palette) +
  ylab("Study count") 
impacttype_plot_0 <- impacttype_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

impacttype_plot1 <- impacttype_plot +
  scale_fill_manual(
    values = impacttype_count$palette[1:3],
    limits=c("Ecological",
             "Social",
             "Both")
  ) +
  guides(fill = guide_legend(title = "Impact type"))

impacttype_plot2 <- impacttype_plot +
  scale_fill_manual(
    values = "white",
    limits=c("")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

impacttype_legend1 <- g_legend(impacttype_plot1) # extract legend
impacttype_legend2 <- g_legend(impacttype_plot2) # extract legend
impacttype_plots <- grid.arrange(impacttype_plot_0, impacttype_legend1, ncol=3)

#### close ####

#### mitigation ####
# count mitigation studies
mitigation_count <- count(data, Mitigation.evaluation)
# set factor levels
mitigation_count$Mitigation.evaluation <- mitigation_count$Mitigation.evaluation %>%
  as.factor() %>%
  factor(levels=c("Yes", "No"))
mitigation_count <- mitigation_count[complete.cases(mitigation_count), ]
# set palette
n_col <- length(levels(mitigation_count$Mitigation.evaluation))
palette <- rev(color_palette(my_pal, n = n_col))
mitigation_count <- mutate(mitigation_count, palette = as.vector(palette))
# stacked bar plot
mitigation_plot <- ggplot(mitigation_count,
                          aes(fill = Mitigation.evaluation, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank()
  ) +
  scale_fill_manual(
    values = mitigation_count$palette) +
  ylab("Study count") 
mitigation_plot_0 <- mitigation_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

mitigation_plot1 <- mitigation_plot +
  scale_fill_manual(
    values = mitigation_count$palette[1:2],
    limits=c("Yes",
             "No")
  ) +
  guides(fill = guide_legend(title = "Mitigation evaluation"))

mitigation_plot2 <- mitigation_plot +
  scale_fill_manual(
    values = "white",
    limits=c("")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

mitigation_legend1 <- g_legend(mitigation_plot1) # extract legend
mitigation_legend2 <- g_legend(mitigation_plot2) # extract legend
mitigation_plots <- grid.arrange(mitigation_plot_0, mitigation_legend1, mitigation_legend2, ncol=3)

#### close ####

#### species ####
# mutliple species included
all_species_count <- count(data, Study.species)
multiple_species_count <- subset(all_species_count, grepl(", ", Study.species)==TRUE)
multiple_species_count <- multiple_species_count[rev(order(multiple_species_count$n)),]
#write.csv(multiple_species_count, "outputs/data/multiple_species_count.csv", row.names = FALSE)
# separate study species
species <- separate_rows(data, Study.species, sep = ", ")
# count species
species_count <- count(species, Study.species)
# calculate salmon:other ratio
species_group <- separate_rows(data, Study.animal, sep = ", ")
species_group_count <- count(species_group, Study.animal)
salmon_other_ratio <- (as.integer(subset(species_group_count, Study.animal=="Salmon")[,2]))/sum(species_group_count$n)
round(salmon_other_ratio, 2)
# set factor ordering
species_count$Study.species <- species_count$Study.species %>%
  as.factor() %>%
  factor(levels=c("Atlantic cod (Gadus morhua)",
                  "Gilthead sea bream (Sparus aurata)",
                  "Sea bass (Dicentrus labrax)",
                  "Chinook salmon (Oncorhynchus tshawytscha)",
                  #"Chum salmon (Oncorhynchus keta)",
                  "Coho salmon (Oncorhynchus kisutch)",
                  #"Pink salmon (Oncorhynchus gorbuscha)",
                  "Atlantic salmon (Salmo salar)",
                  "Salmon (unspecified)"))
species_count <- arrange(species_count, Study.species)
# set palette
n_col <- length(unique(species_count$Study.species))
palette <- color_palette(c("#202a2c", "#6b8c92", "#dee6e7", "#f2d9cd", "#f7a382", "#e55634", "#a95c35"))
species_count <- cbind(species_count, palette = as.vector(palette))
# stacked bar plot
species_plot <- ggplot(species_count,
  aes(fill = Study.species, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = species_count$palette) +
  ylab("Study count") 
species_plot_0 <- species_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

species_plot1 <- species_plot +
  scale_fill_manual(
    values = species_count$palette[1:3],
    labels = function(x) {
      x %>%
        gsub("\\(", "\\*\\(", .) %>%
        gsub("\\)", ")\\*", .) %>%
        gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
    },
    limits=c("Atlantic cod (Gadus morhua)",
             "Gilthead sea bream (Sparus aurata)",
             "Sea bass (Dicentrus labrax)")
  ) +
  guides(fill = guide_legend(title = "Study species"))

species_plot2 <- species_plot +
  scale_fill_manual(
    values = species_count$palette[4:7],
    labels = function(x) {
      x %>%
        gsub("\\(", "\\*\\(", .) %>%
        gsub("\\)", ")\\*", .) %>%
        gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
    },
    limits=c("Chinook salmon (Oncorhynchus tshawytscha)",
             "Coho salmon (Oncorhynchus kisutch)",
             "Atlantic salmon (Salmo salar)",
             "Salmon (unspecified)")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

species_legend1 <- g_legend(species_plot1) # extract legend
species_legend2 <- g_legend(species_plot2) # extract legend
species_plots <- grid.arrange(species_plot_0, species_legend1, species_legend2, ncol=3)

#### close ####

#### production stage ####
# separate study species
production <- separate_rows(data, Production.stage, sep = ", ")
# count species
production_count <- count(production, Production.stage)
production_count <- production_count[complete.cases(production_count), ]
production_count <- subset(production_count, Production.stage!="")
# set factor ordering
production_count$Production.stage <- production_count$Production.stage %>%
  as.factor() %>%
  factor(levels=c("Feed",
                  "Roe",
                  "Fry",
                  "Smolt",
                  "Adult",
                  "Processing",
                  "Not stated"))
production_count <- arrange(production_count, Production.stage)
# set palette
n_col <- length(levels(production_count$Production.stage))
palette <- color_palette(my_pal, n = n_col)
production_count <- mutate(production_count, palette = as.vector(palette))
# stacked bar plot
production_plot <- ggplot(production_count,
                       aes(fill = Production.stage, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = production_count$palette) +
  ylab("Study count") 
production_plot_0 <- production_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

production_plot1 <- production_plot +
  scale_fill_manual(
    values = production_count$palette[1:3],
    limits=c("Feed",
             "Roe",
             "Fry")
  ) +
  guides(fill = guide_legend(title = "Production stage"))

production_plot2 <- production_plot +
  scale_fill_manual(
    values = production_count$palette[4:7],
    limits=c("Smolt",
             "Adult",
             "Processing",
             "Not stated")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

production_legend1 <- g_legend(production_plot1) # extract legend
production_legend2 <- g_legend(production_plot2) # extract legend
production_plots <- grid.arrange(production_plot_0, production_legend1, production_legend2, ncol=3)

#### close ####

#### farming system ####
# separate study species
farming <- separate_rows(data, Farming.system.coding, sep = ", ")
# tidy to remove hyphens
farming$Farming.system.coding <- gsub("-", " ", farming$Farming.system.coding)
# count species
farming_count <- count(farming, Farming.system.coding)
# set factor ordering
farming_count$Farming.system.coding <- farming_count$Farming.system.coding %>%
  as.factor() %>%
  factor(levels=c("Freshwater hatcheries",
                  "Offshore pens",
                  "Large earthen ponds",
                  "Processing plants",
                  "Integrated Multi Trophic Aquaculture (IMTA)",
                  "Recirculating Aquaculture System (RAS)"))
farming_count <- arrange(farming_count, Farming.system.coding)
# set palette
n_col <- length(levels(farming_count$Farming.system.coding))
palette <- color_palette(my_pal, n = n_col)
farming_count <- mutate(farming_count, palette = as.vector(palette))
# stacked bar plot
farming_plot <- ggplot(farming_count,
                          aes(fill = Farming.system.coding, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = farming_count$palette) +
  ylab("Study count") 
farming_plot_0 <- farming_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

farming_plot1 <- farming_plot +
  scale_fill_manual(
    values = farming_count$palette[1:3],
    limits=c("Freshwater hatcheries",
             "Offshore pens",
             "Large earthen ponds")
  ) +
  guides(fill = guide_legend(title = "Farming system"))

farming_plot2 <- farming_plot +
  scale_fill_manual(
    values = farming_count$palette[4:6],
    limits=c("Processing plants",
             "Integrated Multi Trophic Aquaculture (IMTA)",
             "Recirculating Aquaculture System (RAS)")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

farming_legend1 <- g_legend(farming_plot1) # extract legend
farming_legend2 <- g_legend(farming_plot2) # extract legend
farming_plots <- grid.arrange(farming_plot_0, farming_legend1, farming_legend2, ncol=3)

#### close ####

#### funding body ####
# separate study species
fundertype <- separate_rows(data, Funding.body, sep = ", ")
# count species
fundertype_count <- count(fundertype, Funding.body)
# set factor ordering
fundertype_count$Funding.body <- fundertype_count$Funding.body %>%
  as.factor() %>%
  factor(levels=c("Research institute",               
                  "International body",
                  "NGO",
                  "Government",
                  "Industry",
                  "Not funded",
                  "Not reported"))
fundertype_count <- arrange(fundertype_count, Funding.body)
# set palette
n_col <- length(levels(fundertype_count$Funding.body))
palette <- color_palette(my_pal, n = n_col)
fundertype_count <- mutate(fundertype_count, palette = as.vector(palette))
# stacked bar plot
fundertype_plot <- ggplot(fundertype_count,
                          aes(fill = Funding.body, y = n, x = 3)
) +
  geom_bar(stat = "identity") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.x  = element_blank(),
    axis.title.y  = element_blank(),
    legend.text = element_markdown()
  ) +
  scale_fill_manual(
    values = fundertype_count$palette) +
  ylab("Study count") 
fundertype_plot_0 <- fundertype_plot + 
  coord_flip() +
  guides(fill = "none") +
  scale_y_reverse() +
  scale_x_discrete(as.character(0:1))

fundertype_plot1 <- fundertype_plot +
  scale_fill_manual(
    values = fundertype_count$palette[1:3],
    limits=c("Research institute",               
             "International body",
             "NGO")
  ) +
  guides(fill = guide_legend(title = "Funding body"))

fundertype_plot2 <- fundertype_plot +
  scale_fill_manual(
    values = fundertype_count$palette[4:7],
    limits=c("Government",
             "Industry",
             "Not funded",
             "Not reported")
  ) + 
  guides(fill = guide_legend(title = ""))

## Function to extract legend
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 

fundertype_legend1 <- g_legend(fundertype_plot1) # extract legend
fundertype_legend2 <- g_legend(fundertype_plot2) # extract legend
fundertype_plots <- grid.arrange(fundertype_plot_0, fundertype_legend1, fundertype_legend2, ncol=3)

#### close ####

### full composite plot ####
#(figure 4)
# create composite plot
max_width <- unit.pmax(species_legend1$widths, species_legend2$widths,
                       production_legend1$widths, production_legend2$widths,
                       farming_legend1$widths, farming_legend2$widths,
                       studytype_legend1$widths, studytype_legend2$widths,
                       studydesign_legend1$widths, studydesign_legend2$widths,
                       impacttype_legend1$widths, impacttype_legend2$widths,
                       fundertype_legend1$widths, fundertype_legend2$widths,
                       mitigation_legend1$widths, mitigation_legend2$widths)
species_legend1$widths <- max_width; species_legend2$widths <- max_width
production_legend1$widths <- max_width; production_legend2$widths <- max_width
farming_legend1$widths <- max_width; farming_legend2$widths <- max_width
studytype_legend1$widths <- max_width; studytype_legend2$widths <- max_width
studydesign_legend1$widths <- max_width; studydesign_legend2$widths <- max_width
impacttype_legend1$widths <- max_width; impacttype_legend2$widths <- max_width
fundertype_legend1$widths <- max_width; fundertype_legend2$widths <- max_width
mitigation_legend1$widths <- max_width; mitigation_legend2$widths <- max_width

# save plot
jpeg(file="outputs/figures/figure4.jpg",
    width=30,
    height=30,
    units="cm",
    res=300)
grid.arrange(species_plot_0, species_legend1, species_legend2,
             production_plot_0, production_legend1, production_legend2,
             farming_plot_0, farming_legend1, farming_legend2,
             studytype_plot_0, studytype_legend1, studytype_legend2,
             studydesign_plot_0, studydesign_legend1, studydesign_legend2,
             impacttype_plot_0, impacttype_legend1, impacttype_legend2,
             mitigation_plot_0, mitigation_legend1, mitigation_legend2,
             fundertype_plot_0, fundertype_legend1, fundertype_legend2,
             ncol=3, nrow=8,
             widths=c(1.5, 0.7, 0.7))
dev.off()
 
#### close ####


#### OTHER PLOTS ####

#### impact category ####
impactcat <- separate_rows(data, Impact.category, sep = ", ")
impactcat <- cbind(impactcat, str_split_fixed(impactcat$Impact.category, " \\> ", 3))
colnames(impactcat)[colnames(impactcat) == '1'] <- 'impact_broad'
colnames(impactcat)[colnames(impactcat) == '2'] <- 'impact_mid'
colnames(impactcat)[colnames(impactcat) == '3'] <- 'impact_fine'
# count funder
impact_count <- count(impactcat, Impact.category)
impact_count <- cbind(str_split_fixed(impact_count$Impact.category, " \\> ", 3),impact_count)
colnames(impact_count)[colnames(impact_count) == '1'] <- 'Broad impact'
colnames(impact_count)[colnames(impact_count) == '2'] <- 'Impact type'
colnames(impact_count)[colnames(impact_count) == '3'] <- 'Impact outcome'
impact_count <- subset(impact_count, select=-Impact.category)
impact_count <- arrange(impact_count, -n)
impact_count <- impact_count[complete.cases(impact_count), ]
write.csv(impact_count, "outputs/data/impact_count.csv", row.names = FALSE)
#impactbroad_count <- count(impactcat, impact_broad)
#impactmid_count <- count(impactcat, impact_mid)
#impactfine <- count(impactcat, impact_fine)

#### close ####

#### impact type multiple ####
# separate study species
#studydesign <- separate_rows(data, Study.design, sep = ", ")
# tidy labels
impacttype <- data
# filter for only multiple study designs
impacttype <- impacttype[grep(",", impacttype$Impact.type),]
impacttype$DOI <- gsub("Not found", "", impacttype$DOI)
impacttype_table <- data.frame("Article; Country" = paste0(gsub(" ", " \\(", impacttype$Author.year), ")\n",
                                                  impacttype$Study.country),
                                "Species; Production stage" = paste0(impacttype$Study.species,
                                                   "\n",
                                                   impacttype$Production.stage),
                                "Impact category" = gsub(", ", "\n", impacttype$Impact.category),
                                "Article study types" = impacttype$Study.type
                                )
# count species
write.csv(impacttype_table, "outputs/data/impacttype_table.csv", row.names = FALSE)

#### close ####

#### multiple study designs ####
studydesign <- data
studydesign$Study.design <- unname(sapply(studydesign$Study.design, function(x) {
  paste(sort(trimws(strsplit(x[1], ',')[[1]])), collapse=', ')} ))
studydesign <- studydesign[grep(",", studydesign$Study.design),]
# count species
studydesign_count <- count(studydesign, Study.design)
studydesign_count <- studydesign_count[complete.cases(studydesign_count), ]
studydesign_count <- subset(studydesign_count, Study.design!="")
studydesign_count <- arrange(studydesign_count, -n)
write.csv(studydesign_count, 'outputs/data/studydesign_count.csv', row.names = FALSE)
#### close ####

#### study length ####
studylength <- data
studylength$Study.length..months. <- trimws(tolower(studylength$Study.length..months.))
studylength$Study.length..months. <- gsub("not stated", NA, studylength$Study.length..months.)
studylength$Study.length..months. <- gsub("?", NA, studylength$Study.length..months.)
studylength$Study.length..months. <- gsub("not specified", NA, studylength$Study.length..months.)
studylengthdat <- studylength$Study.length..months.[!is.na(studylength$Study.length..months.)]
# tidy data
df <- data.frame(length=as.integer(studylengthdat))
df <- count(df, length)
# plot
ggplot(df, aes(x = as.integer(length))) +
  geom_histogram(fill="#e2b8a2", colour="#577c84") +
  theme_minimal() +
  ylab("Number of studies") +
  xlab("Study length (months)") +
  scale_y_continuous(labels = function(x) sprintf("%.0f", x))

# by impact type
studylength <- data
# tidy labels
studylength$Impact.type <- gsub("Ecological, Social", "Both", studylength$Impact.type)
studylength$Impact.type <- gsub("Social, Ecological", "Both", studylength$Impact.type)
# set factor ordering
studylength$Impact.type <- studylength$Impact.type %>%
  as.factor() %>%
  factor(levels=c("Ecological",
                  "Social",
                  "Both"))
plot <- ggplot(studylength, aes(x = as.integer(Study.length..months.), fill=Impact.type)) +
  geom_histogram(colour="#2c454a", binwidth=1) +
  scale_fill_manual(values = c("#e2b8a2", "#e55634", "#a8bdbe")) +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.title.x = element_blank(),,
        axis.ticks.x = element_line(color = "black")) +
  ylab("Number of studies") +
  xlab("Study length (months)") +
  guides(fill = guide_legend(title = "Impact type")) +
  scale_x_continuous(breaks=seq(2,24,2), limits=c(0,24))
plot1 <- plot + 
  guides(fill="none")
plot2 <- ggplot(studylength, aes(x = as.integer(Study.length..months.), fill=Impact.type)) +
  geom_histogram(colour="#2c454a", binwidth=5) +
  scale_fill_manual(values = c("#e2b8a2", "#e55634", "#a8bdbe")) +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.ticks.x = element_line(color = "black")) +
  ylab("Number of studies") +
  xlab("Study length (months)") +
  ylim(0,33) +
  guides(fill="none") +
  scale_x_continuous(breaks=seq(25,125,25), limits=c(25,125))
g_legend <- function(a.gplot){ 
  tmp <- ggplot_gtable(ggplot_build(a.gplot)) 
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box") 
  legend <- tmp$grobs[[leg]] 
  legend
} 
legend <- g_legend(plot) # extract legend
# plot
jpeg(file="outputs/figures/figure14.jpg",
     width=30,
     height=18,
     units="cm",
     res=300)
grid.arrange(plot1, plot2, legend,
             ncol=3, nrow=1,
             widths=c(1.5, 1, 0.3),
             bottom = textGrob(
               "Study length (months)",
               gp = gpar(fontsize = 11),
               hjust = 4.75,
               x = 1
             ))
dev.off()

#### close ####

#### choropleth and eviatlas data ####
country <- data
country$Study.country <- gsub("United Kingdom of Great Britain and Northern Ireland \\(the\\)", "United Kingdom", country$Study.country)
country$Study.country <- gsub("United States of America \\(the\\)", "United States of America", country$Study.country)
country <- separate_rows(country, Study.country, sep = ", ")
country_count <- count(country, Study.country)
write.csv(country_count, "outputs/data/country_count.csv", row.names = FALSE)

eviatlasdata <- data %>%
  separate_rows(Study.species, sep = ", ")
eviatlasdata$latitude <- sub('\\s*,.*','', eviatlasdata$Study.latitude...longitude) 
eviatlasdata$longitude <- sub("^.*?, ", "", eviatlasdata$Study.latitude...longitude)
write.csv(eviatlasdata, "outputs/data/eviatlasdata.csv", row.names = FALSE)

#### close ####

