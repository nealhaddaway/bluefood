library(tidyverse)
library(ggtext)
library(readxl)
library(scales)

# load data
fishproduction <- read_excel("data/fishproduction.xlsx")
fishproduction$Species <- fishproduction$Species %>%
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
#  reconstruct theme minimal with element_markdown() for y axis text
theme_minimal_reconstructed <- function(base_size = 11, base_family = "") {
  theme(
    line = element_line(colour = "black", size = 0.5, linetype = 1,
                        lineend = "butt"),
    rect = element_rect(fill = "white", colour = NA, size = 0.5),
    text = element_text(family = base_family, face = "plain",
                        colour = "black", size = base_size,
                        hjust = 0.5, vjust = 0.5, angle = 0,
                        lineheight = 0.9),
    axis.title = element_text(size = rel(1), colour = "black"),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.text = element_text(colour = "black", size = rel(0.8)),
    axis.text.y = ggtext::element_markdown(),  # <- your italics
    axis.ticks = element_line(colour = "black"),
    axis.ticks.length = unit(5, "pt"),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.text = element_text(size = rel(0.8)),
    legend.title = element_text(size = rel(0.8), face = "bold"),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.major = element_line(colour = "grey90"),
    panel.grid.minor = element_line(colour = "grey95"),
    panel.spacing = unit(1, "lines"),
    plot.background = element_rect(colour = NA),
    plot.title = element_text(size = rel(1.2), face = "bold"),
    plot.subtitle = element_text(size = rel(1)),
    plot.caption = element_text(size = rel(0.7)),
    strip.background = element_rect(fill = "grey85", colour = NA),
    strip.text = element_text(size = rel(0.8))
  )
}
# save plot
jpeg(file="outputs/figures/fishproduction_plot.jpg",
     width=22.5,
     height=15,
     units="cm",
     res=300)
ggplot(fishproduction,
       aes(y = Species, x = `Production (tonnes)`, fill = Species)) +
  geom_bar(position = "stack", stat = "identity")  +
  ylab("Species") +
  xlab("Production (tonnes)") +
  guides(fill = "none") +
  theme_minimal_reconstructed() +
  theme(axis.text.y = ggtext::element_markdown()) +
  scale_y_discrete(
    limits = rev,
    labels = function(x) {
      x %>%
        gsub("\\(", "*(", .) %>%
        gsub("\\)", ")*", .) %>%
        gsub("\\*\\(unspecified\\)\\*", "(unspecified)", .)
    }
  ) +
  scale_x_continuous(breaks=c(seq(0,2500000,500000)),labels = scales::comma) +
  scale_fill_manual(values = species_cols) +
  annotate("text", x = 200000, y = 2, label = "No data", size = 3.5) +
  annotate("text", x = 200000, y = 4, label = "No data", size = 3.5) +
  annotate("text", x = 200000, y = 5, label = "No data", size = 3.5)
dev.off()
