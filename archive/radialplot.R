#========================
# Libraries
#========================
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(ggraph)
library(igraph)
library(scales)
remotes::install_github("davidsjoberg/ggsankey"); library(ggsankey)
library(taylor) # colour palettes

#========================
# Read data
#========================
# load data
data <- read.csv('data/data.csv')
#remove excludes
data <- subset(data, include.exclude=="include")
tidy <- data

#========================
# Preprocess: split Impact.category into hierarchical levels
#========================
tidy_long <- tidy %>%
  select(Rayyan.ID, Impact.category) %>%
  separate_rows(Impact.category, sep = ",\\s*") %>%
  mutate(
    levels = str_split(Impact.category, " > "),
    inner = sapply(levels, `[`, 1),
    middle = sapply(levels, `[`, 2),
    outer = sapply(levels, `[`, 3)
  )

# remove NAs
tidy_long <- subset(tidy_long, Impact.category!="")
tidy_long <- subset(tidy_long, Impact.category!="?")

# copy 2nd level over to NAs for 2-level categories
for(i in 1:nrow(tidy_long)){
  if(is.na(tidy_long$outer[i])){
    tidy_long$outer[i] <- tidy_long$middle[i]
  }
}

#========================
# Make edges
#========================
edges <- tidy_long %>% 
  select(middle, outer, Rayyan.ID) %>% 
  distinct() %>% 
  group_by(middle, outer, Rayyan.ID) %>% 
  summarise(count = n()) %>% 
  ungroup() %>% 
  mutate(step0 = "Total") %>% 
  mutate(step1 = paste0(middle, "-", middle)) %>% 
  mutate(step2 = paste0(middle, "-", outer)) %>% 

  ## from geom_sankey
  make_long(step0, step1, step2, value = count) %>% 
  rename("from" = node , "to" = next_node) %>% 
  select(from, to) %>% 
  filter(!is.na(to)) %>% 
  distinct()

Total <- tidy_long %>% 
  select(Rayyan.ID) %>% 
  distinct() %>% 
  summarise(count = n()) %>% 
  mutate(from = "Total") %>% 
  select(from, count)

Broadgroup <- tidy_long %>% 
  select(Rayyan.ID, middle) %>% 
  distinct() %>% 
  group_by(middle) %>% 
  summarise(count = n()) %>% 
  mutate(from = paste0(middle, "-", middle)) %>% 
  ungroup() %>% 
  select(from, count)
#temporarily remove blanks
Broadgroup <- Broadgroup[3:4,]

factorg <- tidy_long %>% 
  select(Rayyan.ID, middle, outer) %>% 
  distinct() %>% 
  group_by(middle, outer) %>% 
  summarise(count = n()) %>% 
  mutate(from = paste0(middle, "-", outer )) %>% 
  ungroup() %>% 
  select(from, count)

allcounts <- rbind(Total, Broadgroup, factorg) 

vertices <- merge(edges, allcounts, by = c("from"), all = TRUE) %>% 
  distinct() %>% 
  mutate( group = sub("-.*", "", from)) %>% 
  mutate( label = sub(".*-", "", from)) %>% 
  mutate(label1 = str_replace_all(label, "_", " > ")) %>% 
  mutate(label = paste0(label1, " (n=", count, ")")) %>% 
  select(from, count, group, label) %>% 
  distinct()
vertices <- vertices %>% 
  mutate(group = factor(group, levels=c("Attitudes",
                                        "Cultural practices",
                                        "Employment",
                                        "Inequality",
                                        "Land and resource access",
                                        "Local economy",
                                        "Traditional livelihoods",
                                        "Microbial",
                                        "Pathogens",
                                        "Plankton",
                                        "Plants",
                                        "Epiphytes",
                                        "Benthos",
                                        "Epibenthos",
                                        "Crustacea",
                                        "Gastropoda",
                                        "Wild fish",
                                        "Birds",
                                        "Marine mammals")))

############# plot
mygraph <-  graph_from_data_frame(edges, vertices = vertices)

gdf <-  ggraph::create_layout(mygraph, layout = 'dendrogram', circular = TRUE) %>% 
  mutate(count = case_when(name == "Total" ~ NA, 
                           TRUE ~ count))

gdf <- gdf %>% 
  mutate(group = factor(group, levels=c("Attitudes",
                                        "Cultural practices",
                                        "Employment",
                                        "Inequality",
                                        "Land and resource access",
                                        "Local economy",
                                        "Traditional livelihoods",
                                        "Microbial",
                                        "Pathogens",
                                        "Plankton",
                                        "Plants",
                                        "Epiphytes",
                                        "Benthos",
                                        "Epibenthos",
                                        "Crustacea",
                                        "Gastropoda",
                                        "Wild fish",
                                        "Birds",
                                        "Marine mammals")))

#Make the plot
my_pal <- color_palette(c("#2c454a", "#577c84", "#a8bdbe", "#e2b8a2", "#ff9d78", "#EA6643"))
palette <- color_palette(my_pal, n = 23)
my_pal1 <- color_palette(c("#2c454a", "#577c84", "#a8bdbe"))
palette1 <- color_palette(my_pal1, n = 7)
my_pal2 <- color_palette(c("#e2b8a2", "#ff9d78", "#EA6643"))
palette2 <- color_palette(my_pal2, n = 12)
palette <- c(as.vector(palette1), as.vector(palette2))

ggraph(gdf) + 
  ggraph::geom_edge_diagonal(colour="grey") +
  geom_node_point(aes(size = count, colour = group)) +
  ggraph::geom_node_text(aes(x = x*1.15, y=y*1.15, 
                             filter = leaf, ### only have labels on leafs 
                             label = label, 
                             lineheight = 0.8, # so the second line (n=) is a bit closer to the first
                             angle = -((-node_angle(x, y)+90)%%180)+90, 
                             hjust='outward', colour=group), 
                         size=6.5, #leaf text size
                         alpha=1) +
  ggplot2::scale_colour_manual(values = palette, name = ""
                               , 
                               breaks = c("Attitudes",
                               "Cultural practices",
                               "Employment",
                               "Inequality",
                               "Land and resource access",
                               "Local economy",
                               "Traditional livelihoods",
                               "Microbial",
                               "Pathogens",
                               "Plankton",
                               "Plants",
                               "Epiphytes",
                               "Benthos",
                               "Epibenthos",
                               "Crustacea",
                               "Gastropoda",
                               "Wild fish",
                               "Birds",
                               "Marine mammals")
  ) +
  guides(colour = guide_legend(override.aes = list(size = 5)))  +
  ggplot2::scale_size_continuous(range = c(2, 20)) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position='bottom', 
    legend.justification = "center",
    legend.direction='horizontal', 
    legend.box = "vertical"
  ) +
  ggplot2::expand_limits(x = c(-2, 2), y = c(-2, 2)) +
  ggplot2::labs(size = "")+
  coord_fixed(clip = "off") +
  theme(text = element_text(size = 20))

ggsave("outputs/figures/salmon radial plot.pdf", 
       width = 16, height =16, units = "in", dpi = 600, pointsize = 12)


