library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)

path <- "event_ipt_template_v2_example_data (2).xlsx"   # change to match your file name
slope_colours <- c("North slope" = "#1B9E77", "South slope" = "#D95F02")

common_names <- c(
  "Aegithalos caudatus" = "Long-tailed tit",   "Alcedo atthis" = "Kingfisher",
  "Certhia familiaris" = "Treecreeper",        "Streptopelia decaocto" = "Collared dove",
  "Corvus corax" = "Raven",                    "Corvus cornix" = "Carrion/hooded crow",
  "Corvus corone" = "Carrion/hooded crow",     "Corvus frugilegus" = "Rook",
  "Corvus monedula" = "Jackdaw",               "Corvus modedula" = "Jackdaw",
  "Pica pica" = "Magpie",                      "Pyrrhocorax pyrrhocorax" = "Red-billed chough",
  "Emberiza schoeniclus" = "Reed bunting",     "Carduelis carduelis" = "Goldfinch",
  "Fringilla coelebs" = "Chaffinch",           "Fingilla coelebs" = "Chaffinch",
  "Linaria cannabina" = "Linnet",              "Spinus spinus" = "Siskin",
  "Chloris chloris" = "Greenfinch",            "Delichon urbicum" = "House martin",
  "Hirundo rustica" = "Swallow",               "Anthus petrosus" = "Rock pipit",
  "Anthus pratensis" = "Meadow pipit",         "Motacilla alba" = "Pied wagtail",
  "Motacilla cinerea" = "Grey wagtail",        "Erithacus rubecula" = "Robin",
  "Saxicola rubicola" = "Stonechat",           "Cyanistes caeruleus" = "Blue tit",
  "Parus major" = "Great tit",                 "Periparus ater" = "Coal tit",
  "Phylloscopus collybita" = "Chiffchaff",     "Phylloscopus inornatus" = "Yellow-browed warbler",
  "Phyloscopus inornatus" = "Yellow-browed warbler",
  "Prunella modularis" = "Dunnock",            "Regulus regulus" = "Goldcrest",
  "Sylvia atricapilla" = "Blackcap",           "Troglodytes troglodytes" = "Wren",
  "Turdus iliacus" = "Redwing",                "Turdus illiacus" = "Redwing",
  "Turdus merula" = "Blackbird",               "Turdus philomelos" = "Song thrush",
  # bats
  "Barbastella barbastellus" = "Barbastelle",  "Eptesicus serotinus" = "Serotine",
  "Myotis alcathoe" = "Alcathoe bat",          "Myotis bechsteinii" = "Bechstein's bat",
  "Myotis brandtii" = "Brandt's bat",          "Myotis daubentonii" = "Daubenton's bat",
  "Myotis mystacinus" = "Whiskered bat",       "Myotis nattereri" = "Natterer's bat",
  "Myotis natterei" = "Natterer's bat",        "Nyctalus leisleri" = "Leisler's bat",
  "Nyctalus noctula" = "Noctule",              "Pipistrellus nathusii" = "Nathusius' pipistrelle",
  "Pipistrellus pipistrellus" = "Common pipistrelle", "Pipistellus pipistrellus" = "Common pipistrelle",
  "Pipistrellus pygmaeus" = "Soprano pipistrelle",
  "Plecotus auritus" = "Brown long-eared bat", "Plectos auritus" = "Brown long-eared bat",
  "Plectous auritus" = "Brown long-eared bat", "Plecotus austriacus" = "Grey long-eared bat",
  "Plectous austriacus" = "Grey long-eared bat", "Pleoctus austriacus" = "Grey long-eared bat")

occ <- read_excel(path, sheet = "Associated Occurrences", col_types = "text") %>%
  filter(str_detect(eventID, "^(NS|SS)-"))

occ %>%
  filter(!is.na(occurrenceStatus)) %>%
  distinct(eventID) %>%
  mutate(group = if_else(str_detect(eventID, "AUBA"), "Bats", "Birds"),
         slope = if_else(str_starts(eventID, "NS"), "North slope", "South slope")) %>%
  count(group, slope, name = "recording_sessions") %>%
  print()

records <- occ %>%
  filter(occurrenceStatus == "1", !is.na(scientificName)) %>%     
  mutate(common = unname(common_names[str_squish(scientificName)]),
         group  = if_else(str_detect(eventID, "AUBA"), "Bats", "Birds"),
         slope  = if_else(str_starts(eventID, "NS"), "North slope", "South slope"))

records %>% filter(is.na(common)) %>% distinct(scientificName) %>% print()

detections <- records %>%
  distinct(group, slope, eventID, common) %>%
  count(group, slope, common, name = "sessions") %>%
  complete(nesting(group, common), slope, fill = list(sessions = 0))

n_species <- detections %>%
  filter(sessions > 0) %>%
  count(group, slope, name = "species") %>%
  mutate(group = factor(group, c("Birds", "Bats")))
print(n_species)

p_species <- ggplot(n_species, aes(group, species, fill = slope)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = species), position = position_dodge(width = 0.8), vjust = -0.5, size = 6) +
  scale_fill_manual(values = slope_colours) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "How many different birds and bats were recorded?",
       subtitle = "Number of species recorded on each slope",
       x = NULL, y = "Number of species", fill = NULL) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.x = element_blank(), legend.position = "top")
print(p_species)
ggsave("fig_bird_bat_species.png", p_species, width = 7, height = 5, dpi = 300)

species_chart <- function(d, title) {
  ggplot(d, aes(reorder(common, sessions, sum), sessions, fill = slope)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    geom_text(aes(label = sessions), position = position_dodge(width = 0.8), hjust = -0.3, size = 4) +
    coord_flip() +
    scale_fill_manual(values = slope_colours) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = title, subtitle = "Number of recording sessions that picked each one up",
         x = NULL, y = "Number of recording sessions", fill = NULL) +
    theme_minimal(base_size = 14) +
    theme(panel.grid.major.y = element_blank(), legend.position = "top")
}

top_birds <- detections %>%
  filter(group == "Birds") %>%
  group_by(common) %>% summarise(total = sum(sessions)) %>%
  slice_max(total, n = 10, with_ties = FALSE) %>%
  pull(common)

p_birds <- species_chart(filter(detections, common %in% top_birds), "The ten birds recorded most often")
p_bats  <- species_chart(filter(detections, group == "Bats"),       "The bats recorded")
print(p_birds); print(p_bats)
ggsave("fig_top_birds.png", p_birds, width = 8, height = 6, dpi = 300)
ggsave("fig_bats.png",      p_bats,  width = 8, height = 7, dpi = 300)

all_species <- detections %>%
  pivot_wider(names_from = slope, values_from = sessions) %>%
  arrange(group, desc(`North slope` + `South slope`))
write.csv(all_species, "bird_bat_species_list.csv", row.names = FALSE)