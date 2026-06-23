# load in map database, separate lat long into different rows for each location

evatlasdata <- read.csv(file.choose())
evatlasdata_long <- separate_rows(evatlasdata, Study.latitude...longitude, sep = " / ")
evatlasdata_long <- evatlasdata_long[,1:30]

evatlasnew <- cbind(evatlasdata_long, str_split_fixed(evatlasdata_long$Study.latitude...longitude, ", ", 2))
colnames(evatlasnew)[31:32] <- c("latitude", "longitude")

evatlasnew$Study_species <- evatlasnew$Study.species
evatlasnew$Study_species <- gsub('Atlantic salmon \\(Salmo salar\\), Coho salmon \\(Oncorhynchus kisutch\\), Chinook salmon \\(Oncorhynchus tshawytscha\\)', 'Multiple salmon spp.', evatlasnew$Study_species)
evatlasnew$Study_species <- gsub('Atlantic salmon \\(Salmo salar\\), Chinook salmon \\(Oncorhynchus tshawytscha\\), Coho salmon \\(Oncorhynchus kisutch\\)', 'Multiple salmon spp.', evatlasnew$Study_species)
evatlasnew$Study_species <- gsub('Atlantic salmon \\(Salmo salar\\), Chinook salmon \\(Oncorhynchus tshawytscha\\)', 'Multiple salmon spp.', evatlasnew$Study_species)
evatlasnew$Study_species <- gsub('Atlantic salmon \\(Salmo salar\\), Coho salmon \\(Oncorhynchus kisutch\\)', 'Multiple salmon spp.', evatlasnew$Study_species)
evatlasnew$Study_species <- gsub('Salmon \\(unspecified\\), Atlantic salmon \\(Salmo salar\\)', 'Multiple salmon spp.', evatlasnew$Study_species)

write.csv(evatlasnew, 'evatlasnew.csv', row.names = FALSE)
#write.csv(evatlasdata, 'data/data.csv', row.names = FALSE)
