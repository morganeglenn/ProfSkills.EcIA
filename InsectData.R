library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

#importing and assigning data
path   <- "COMBINED INSECT DATA COPY.xlsx"
events <- read_excel(path, sheet = "Sampling Events")
occ    <- read_excel(path, sheet = "Associated Occurrences") %>%
  fill(eventID)

#fixing coordinates in events table
events <- events %>%
  mutate(decimalLongitude = case_when(
    eventID == "NS-INS-SN-149-AG3" ~ -5.278017,
    eventID == "NS-INS-SN-149-AG4" ~ -5.277717,
    TRUE                           ~ decimalLongitude))

#organizing sweep netting/brush beating data
sweep <- occ %>%
  filter(!grepl("-MT-", eventID)) %>%
  group_by(eventID) %>%
  summarise(individuals = sum(organismQuantity[scientificName != "Ixodida"])) %>%
  left_join(events, by = "eventID") %>%
  mutate(
    side    = ifelse(startsWith(eventID, "NS"), "North", "South"),
    habitat = recode(sub(".*-([A-Z]+)[0-9]+$", "\\1", eventID),
                     H = "Heathland", BG = "Bog", W = "Woodland",
                     B = "Bracken", AG = "Acid grassland", S = "Scrub"))

#individuals per sampling point plot
p_sweep <- ggplot(sweep, aes(habitat, individuals)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, height = 0, alpha = 0.6) +
  facet_wrap(~ side, scales = "free_x") +
  labs(x = "Habitat", y = "Individuals per sampling point (ticks excluded)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_sweep)
ggsave("insect_sweep_by_habitat.png", p_sweep, width = 8, height = 5, dpi = 300)

#map of sampling points
p_map <- ggplot(sweep, aes(decimalLongitude, decimalLatitude)) +
  geom_point(aes(size = individuals, colour = habitat), alpha = 0.7) +
  coord_quickmap() +
  labs(x = "Longitude", y = "Latitude", size = "Individuals", colour = "Habitat") +
  theme_minimal()
print(p_map)
ggsave("insect_sampling_map.png", p_map, width = 7, height = 7, dpi = 300)

#organizing moth trap data
moth_names <- tribble(
  ~scientificName,     ~commonName,
  "Athetis hospes", "Porter's Rustic",
  "Celypha lacunana", "Common Marble",
  "Halyzia sedecimguttata", "Orange Ladybird",
  "Phiaris palustrana", "Northern Marble",
  "Anchoscelis lunosa", "Lunar Underwing",
  "Phlogophora meticulosa", "Angel Shades",
  "Noctua pronuba", "Large Yellow Underwing",
  "Eugnorisma glareosa", "Autumnal Rustic",
  "Aporophyla nigra", "Black Rustic",
  "Gortyna flavago", "Frosted Orange Moth",
  "Xestia xanthographa", "Square-spot Rustic",
  "Forficula auricularia", "Common Earwig",
  "Pedicia rivosa", "Hairy-eyed Cranefly",
  "Colostygia pectinataria", "Green Carpet",
  "Athalia rosae", "Turnip Sawfly",
  "Valenzuela burmeisteri", "Barklouse",
  "Rivula sericealis", "Straw Dot",
  "Chloroclysta siterata", "Red-green Carpet",
  "Xestia c-nigrum", "Setaceous Hebrew Character",
  "Denticucullus pygmina", "Small Wainscot"
)

moths <- occ %>%
  filter(grepl("-MT-", eventID), taxonRank == "species") %>%
  mutate(side = ifelse(startsWith(eventID, "NS"), "North", "South")) %>%
  group_by(side, scientificName) %>%
  summarise(individuals = sum(organismQuantity), .groups = "drop") %>%
  left_join(moth_names, by = "scientificName") %>%
  mutate(label = ifelse(is.na(commonName), scientificName,
                        paste0(commonName, "\n(", scientificName, ")")))

#individuals per moth species plot
p_moth <- ggplot(moths, aes(reorder(label, individuals), individuals)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ side, scales = "free_y") +
  labs(x = NULL, y = "Individuals") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 7))
print(p_moth)
ggsave("insect_moth_species.png", p_moth, width = 11, height = 8, dpi = 300)

