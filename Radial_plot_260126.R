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
#========================
# Read data
#========================
# load data
#data <- read.csv(file.choose())
data <- read.csv('data/data.csv')
#remove excludes
#tidy <- subset(data, include.exclude=="include") ## no excldues
tidy <- data

#========================
# Preprocess: split Impact.category into hierarchical levels
#========================

order <- c(
  "Attitudes",
  "Cultural practices",
  "Employment",
  "Inequality",
  "Land and resource access",
  "Local economy",
  "Poverty",
  "Traditional livelihoods",
  "Well-being",
  "Plants",
  "Epiphytes",
  "Microbial",
  "Pathogens",
  "Plankton",
  "Benthos",
  "Gastropod",
  "Crustacea",
  "Wild fish",
  "Birds",
  "Marine mammals"
)


## figure out what the NA general is.

tidy_long <- tidy %>%
  select(Rayyan.ID, Impact.type, Impact.category) %>% 
  ## remove the hanging comma which is on one end
  mutate(Impact.category = str_replace(Impact.category,  ",\\s*$", "")) %>% 
## ger rid of white space
mutate(across(where(is.character), str_trim)) %>% 
  
## make capitilisation consistent so same factor isnt counted twice 
  mutate( Impact.category = str_replace_all(Impact.category, "(?<=\\> )\\w+",  # lookbehind for '> ' and match the next word
      ~ str_to_title(.x) )) %>% 
  separate_rows(Impact.category, sep = ",\\s*") %>%
  mutate(
    levels = str_split(Impact.category, " > "),
    inner = sapply(levels, `[`, 1),
    middle = sapply(levels, `[`, 2),
    outer = sapply(levels, `[`, 3)
  ) %>%

## fix the crustacea mortality one
mutate(outer = case_when(middle == "Crustacea >Mortality" ~ "Mortality", 
                         TRUE ~ outer)) %>% 
mutate(middle = case_when(middle == "Crustacea >Mortality" ~ "Crustacea", 
                          TRUE ~ middle)) %>%

  
  
  filter(!Impact.category %in% c("", "?"))  %>%  # remove NAs
  mutate(outer = case_when(outer == "" ~ paste0(middle, " general"), 
                           is.na(outer) ~ paste0(middle, " general"),  
                           TRUE ~ outer)) %>% ### empty or NA outer becomes middle category but added general on end else get error as nodes repeated
  mutate(outer = case_when(outer == "Abundance" ~ paste0(middle, " abundance"),
                           TRUE ~ outer)) %>%  ## you don't need this but I found it useful to know which each abundance was referring to, you can hash tag it out if you don;t want it

mutate(
  order = LETTERS[match(middle, order)]) %>%
mutate(order1 = paste0(inner, order)) %>%
mutate(middle = paste0(order1, "££", middle)) %>%
mutate(outer = paste0(order1, "££", outer)) %>%
arrange(order) %>%

mutate(outer = str_to_sentence(outer)) %>% 
mutate(middle = str_to_sentence(middle)) %>% 
mutate(inner = str_to_sentence(inner))
    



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
  mutate(step1 = paste0(middle, "--", middle)) %>% 
  mutate(step2 = paste0(middle, "--", outer)) %>% 
  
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
  mutate(from = paste0(middle, "--", middle)) %>% 
  ungroup() %>% 
  select(from, count)

#temporarily remove blanks <- I haven't run this as with my changes I don't know if it will remove the right things now, no blanks in broad group
#Broadgroup <- Broadgroup[3:4,]

factorg <- tidy_long %>% 
  select(Rayyan.ID, middle, outer) %>% 
  distinct() %>% 
  group_by(middle, outer) %>% 
  summarise(count = n()) %>% 
  mutate(from = paste0(middle, "--", outer )) %>% 
  ungroup() %>% 
  select(from, count)

allcounts <- rbind(Total, Broadgroup, factorg) 

vertices <- merge(edges, allcounts, by = c("from"), all = TRUE) %>% 
  distinct() %>% 
  mutate( group = sub("--.*", "", from)) %>% 
  mutate( label = sub(".*--", "", from)) %>% 
  mutate(label1 = str_replace_all(label, "_", " > ")) %>% 
  mutate(label = paste0(label1, " (n=", count, ")")) %>% 
  select(from, count, group, label) %>% 
  distinct() 


# duplicate issue identified
#nique(vertices$from[duplicated(vertices$from)])
#unique(vertices$to[duplicated(vertices$to)])



############# plot
mygraph <-  graph_from_data_frame(edges, vertices = vertices)


gdf <-  ggraph::create_layout(mygraph, layout = 'dendrogram', circular = TRUE) %>% 
  mutate(count = case_when(name == "Total" ~ NA, 
                           TRUE ~ count)) %>% 
  ## get rid of the things I use to order them
  mutate(group = str_remove(group, "^(Social|Ecological)[A-Za-z]+££")) %>% 
  mutate(label = str_remove(label, "^(Social|Ecological)[A-Za-z]+££")) %>% 
  ## make sure everythings in the right case
  mutate(group = str_to_sentence(group)) %>% 
  mutate(label = str_to_sentence(label)) %>% 
  # get rid of where it says general randomly, obsolete
  mutate(label = str_replace(label, "general \\(n", "\\(n")) %>% 
  ## fix any of the groups which only have one category where the group name isnt already in the label
  mutate(label = case_when(group == "Gastropoda" & label == "Functional diversity (n=1)" ~ "Gastropoda functional diversity (n=1)", 
                           TRUE ~ label)) %>% 
  mutate(label = case_when(group == "Marine mammals" & label == "Behaviour (n=4)" ~ "Marine mammals behaviour (n=4)", 
                           TRUE ~ label))



#Make the plot ## couldnt get color palette to work so changed

counts <- tidy_long %>% select(inner, middle) %>% 
  distinct %>% 
  group_by(inner) %>% 
  summarise(count = n())


#my_pal <- colorRampPalette(c("#2c454a", "#577c84", "#a8bdbe", "#e2b8a2", "#ff9d78", "#EA6643"))
#palette <- as.vector(my_pal(21))
blues <- colorRampPalette(c("#2c454a", "#577c84", "#a8bdbe"))
number_social_cols <- counts %>%
  filter(inner == "Social") %>%
  pull(count) %>%
  blues()

oranges <- colorRampPalette(c("#e2b8a2", "#ff9d78", "#EA6643"))
number_ecol_cols <- counts %>%
  filter(inner == "Ecological") %>%
  pull(count) %>%
  oranges()

#twomore <- c("red", "blue", "grey") # needed two more colours for escaped/farmed fish, change these to what you want or remove from here and below to exclude, added extra cus it seems to want one?
colours <- c(number_social_cols, number_ecol_cols)
palette <- setNames(colours, order)

## check this, if anything comes up, its because they dont have a colour so will be grey
setdiff(unique(gdf$group), names(palette))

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
                                          "Well-being", #just added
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
                                          "Marine mammals"#,
                                          #"Escaped fish", ## added escaped fish as missing
                                          #"Farmed fish" 
                                          )) +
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

ggsave("outputs/figures/figure8.pdf", ## changes sizes so legend didnt overlap with label
       width = 19, height =30, units = "in", dpi = 600, pointsize = 16)


