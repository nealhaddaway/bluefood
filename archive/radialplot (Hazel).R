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
#remotes::install_github("davidsjoberg/ggsankey"); library(ggsankey)
library(ggsankey)
library(taylor) # colour palettes
#========================
# Read data
#========================
# load data
data <- read.csv('data/data.csv')
#remove excludes
tidy <- subset(data, include.exclude=="include")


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
  ) %>%
  filter(!Impact.category %in% c("", "?"))  %>%  # remove NAs
    mutate(outer = case_when(outer == "" ~ paste0(middle, " general"), 
                             is.na(outer) ~ paste0(middle, " general"),  
                           TRUE ~ outer)) %>% ### empty or NA outer becomes middle category but added general on end else get error as nodes repeated
  mutate(outer = case_when(outer == "Abundance" ~ paste0(middle, " abundance"),
                                                         TRUE ~ outer)) ## you don't need this but I found it useful to know which each abundance was referring to, you can hash tag it out if you don;t want it

  
  
# # copy 2nd level over to NAs for 2-level categories <- doing this above now
# for(i in 1:nrow(tidy_long)){
#   if(is.na(tidy_long$outer[i])){
#     tidy_long$outer[i] <- tidy_long$middle[i]
#   }
# }

#========================
# Make edges
#========================
edges <- tidy_long %>% 
  select(middle, outer, Rayyan.ID) %>% 
  distinct() %>% 
  group_by(middle, outer) %>% 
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

#temporarily remove blanks <- I haven't run this as with my changes I don't know if it will remove the right things now, no blanks in broad group
#Broadgroup <- Broadgroup[3:4,]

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
  distinct() %>% 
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
                                        "Marine mammals", 
                                        "Escaped fish", ## added escaped fish as missing
                                        "Farmed fish" ))) ## added farmed fish as missin



# duplicate issue identified
#nique(vertices$from[duplicated(vertices$from)])
#unique(vertices$to[duplicated(vertices$to)])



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
                                        "Marine mammals", 
                                        "Escaped fish", ## added escaped fish as missing
                                        "Farmed fish" ))) ## added farmed fish as missin

#Make the plot ## couldnt get color palette to work so changed
my_pal <- colorRampPalette(c("#2c454a", "#577c84", "#a8bdbe", "#e2b8a2", "#ff9d78", "#EA6643"))
palette <- my_pal(23)
my_pal1 <- colorRampPalette(c("#2c454a", "#577c84", "#a8bdbe"))
palette1 <- my_pal1(7)
my_pal2 <- colorRampPalette(c("#e2b8a2", "#ff9d78", "#EA6643"))
palette2 <- my_pal2(12)
twomore <- c("red", "blue") # needed two more colours for escaped/farmed fish, change these to what you want or remove from here and below to exclude
palette <- c(as.vector(palette1), as.vector(palette2), as.vector(twomore))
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
ggplot2::scale_colour_manual(values = palette, name = "",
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
                              "Marine mammals",
"Escaped fish", ## added escaped fish as missing
"Farmed fish" )) +## added farmed fish as missin)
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

ggsave("salmon radial plotHC.pdf", ## changes sizes so legend didnt overlap with label
       width = 19, height =30, units = "in", dpi = 600, pointsize = 16)


