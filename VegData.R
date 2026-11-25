library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(forcats)
library(tibble)

set.seed(42)

path <- "Veg Copy.xlsx"
out_dir <- "veg_outputs"     # tables (.csv) and figures (.png) are saved here
dir.create(out_dir, showWarnings = FALSE)
stopifnot(file.exists(path))

sheets <- excel_sheets(path)

south_sheet <- grep("Occurrences - South", sheets, value = TRUE)[1]
north_sheet <- grep("Occurrences - North", sheets, value = TRUE)[1]

south <- read_excel(path, sheet = south_sheet, col_types = "text")
north <- read_excel(path, sheet = north_sheet, col_types = "text")
incidentals <- read_excel(path, sheet = "Incidentals", col_types = "text")

tidy_names <- function(df){
  names(df) <- names(df) %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "_") %>%
    str_remove_all("^_+|_+$")
  df
}

clean_slope <- function(df, slope_name) {
  df <- tidy_names(df)
  if(!"featurepoint" %in% names(df)) df$featurepoint <- NA_character_
  df %>%
    transmute(
      slope = slope_name, 
      event_id = str_squish(eventid),
      feature_point = featurepoint, 
      recorder = researcherid, 
      date_raw = eventdate,
      habitat_raw = habitat_type,
      phase1_code = phase_1_habitat_code_jncc, 
      common_name = str_squish(common_name),
      dafor_raw = abundance_dafor, 
      sci_raw = scientificname, 
      lat_raw = decimallatitude, 
      lon_raw = decimallongitude, 
      notes = targetnotes
    )
}

raw <- bind_rows(clean_slope(south, "South"), clean_slope(north, "North"))

has <- function(x, pattern) str_detect(coalesce(x, ""), regex(pattern, ignore_case = TRUE))

sci_fixes <- c(
  "Deschampia"           = "Deschampsia",
  "Vaccinum"             = "Vaccinium",
  "Rhododedron"          = "Rhododendron",
  "Juncus effesus"       = "Juncus effusus",
  "Hypochaeris radicat$" = "Hypochaeris radicata",
  "^Rubus fruticos\\w*"  = "Rubus fruticosus",
  "^Sphagnum.*"          = "Sphagnum spp."
)

dafor_key <- tibble(
  dafor = c("R", "O", "F", "A", "D"),
  dafor_lab = c("Rare", "Occasional", "Frequent", "Abundant", "Dominant"),
  cover_mid = c(2.5, 10, 22.5, 40, 75)
)

veg <- raw %>%
  mutate(
    row_id = row_number(),
    date_parsed = as.Date(date_raw, format = "%d/%m/%Y"),
    flag_date = !is.na(date_parsed) & format(date_parsed, "%Y") != "2026",
    date_fixed  = as.Date(paste(format(date_parsed, "%d/%m"), "2026", sep = "/"),
                          format = "%d/%m/%Y"),
    lat = suppressWarnings(as.numeric(lat_raw)),
    lon = suppressWarnings(as.numeric(lon_raw)),
    flag_coord_missing = is.na(lat) | is.na(lon),
    flag_coord_outside = !flag_coord_missing &
      !(between(lat, 55.4, 55.8) & between(lon, -5.5, -5.0)),
    lat = if_else(flag_coord_outside, NA_real_, lat),
    lon = if_else(flag_coord_outside, NA_real_, lon),
    dafor = str_to_upper(str_sub(str_squish(dafor_raw), 1, 1)),
    flag_dafor_ambiguous = has(dafor_raw, "/"),
    dafor = if_else(dafor %in% dafor_key$dafor, dafor, NA_character_),
    species = sci_raw %>% str_squish() %>% str_replace_all(sci_fixes) %>% str_to_sentence(),
    common_name = str_to_lower(common_name) %>% str_replace("hawthorne", "hawthorn"),
    habitat = habitat_raw %>% str_squish() %>%
      str_replace(regex("acidid", ignore_case = TRUE), "Acidic") %>% str_to_sentence(),
    habitat_class = case_when(
      has(habitat, "mosaic")          ~ "Mosaic (mixed)",
      has(habitat, "bracken")         ~ "Continuous bracken",
      has(habitat, "woodland")        ~ "Woodland",
      has(habitat, "scrub")           ~ "Scrub",
      has(habitat, "bog")             ~ "Bog",
      has(habitat, "heath|moorland")  ~ "Heath / moorland",
      has(habitat, "marsh")           ~ "Marsh / marshy grassland",
      has(habitat, "grassland")       ~ "Grassland",
      TRUE                            ~ "Other"
    ),
    point_id = if_else(
      slope == "South",
      paste(slope, event_id, as.integer(as.numeric(feature_point)), sep = "|"),
      paste(slope, round(lat, 5), round(lon, 5), sep = "|")
    ),
    rhodo_note = has(notes, "rhodod"),
    herbivore_note = has(notes, "graz|sheep|deer|scat|bedding|browsing")
  ) %>%
  left_join(dafor_key, by = "dafor")

quality <- veg %>%
  group_by(slope) %>%
  summarise(
    records            = n(),
    sampling_points    = n_distinct(point_id),
    event_ids          = n_distinct(event_id),
    recorders          = n_distinct(recorder),
    species            = n_distinct(species, na.rm = TRUE),
    rows_without_species = sum(is.na(species)),
    impossible_dates   = sum(flag_date),
    coords_missing     = sum(flag_coord_missing),
    coords_outside_arran = sum(flag_coord_outside),
    dafor_ambiguous    = sum(flag_dafor_ambiguous),
    dafor_missing      = sum(is.na(dafor) & !is.na(species)),
    .groups = "drop"
  )
print(quality)

cat("Duplicated occurrenceIDs in South:",
    sum(duplicated(south$occurrenceID) & !is.na(south$occurrenceID)), "\n")
name_check <- veg %>%
  filter(!is.na(species)) %>%
  count(common_name, species) %>%
  group_by(common_name) %>%
  filter(n_distinct(species) > 1) %>%
  ungroup()
print(name_check)

native_woody <- c("Betula pubescens", "Betula pendula", "Sorbus aucuparia", "Quercus spp.",
                  "Fraxinus excelsior", "Alnus glutinosa", "Crataegus monogyna",
                  "Ilex aquifolium", "Taxus baccata", "Sambucus nigra")
bog_indicators <- c("Sphagnum spp.", "Drosera rotundifolia", "Narthecium ossifragum",
                    "Eriophorum angustifolium", "Erica tetralix")
priority_feature <- function(code) {
  case_when(
    has(code, "E1\\.6")  ~ "Blanket bog",
    has(code, "E1\\.7")  ~ "Wet modified bog",
    has(code, "D2")      ~ "Wet dwarf-shrub heath",
    has(code, "D1")      ~ "Dry dwarf-shrub heath",
    has(code, "A1")      ~ "Broadleaved woodland",
    TRUE                 ~ NA_character_
  )
}

points <- veg %>%
  group_by(slope, point_id) %>%
  summarise(
    event_id      = first(event_id),
    recorder      = first(recorder),
    habitat       = first(habitat),
    habitat_class = first(habitat_class),
    phase1_code   = first(phase1_code),
    lat           = first(lat[!is.na(lat)]),
    lon           = first(lon[!is.na(lon)]),
    richness      = n_distinct(species, na.rm = TRUE),
    rhododendron  = any(species == "Rhododendron ponticum" | rhodo_note, na.rm = TRUE),
    bracken       = any(species == "Pteridium aquilinum", na.rm = TRUE),
    herbivore_evidence = any(herbivore_note, na.rm = TRUE),
    native_woody_present = any(species %in% native_woody),
    bog_indicator_present = any(species %in% bog_indicators),
    .groups = "drop"
  ) %>%
  mutate(priority = priority_feature(phase1_code))

write.csv(points, file.path(out_dir, "points_table.csv"), row.names = FALSE)

#Habitat classes at each sampling point

habitat_comp <- points %>%
  count(slope, habitat_class) %>%
  group_by(slope) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()
print(habitat_comp)
write.csv(habitat_comp, file.path(out_dir, "habitat_composition.csv"), row.names = FALSE)

p_hab <- ggplot(habitat_comp, aes(fct_reorder(habitat_class, prop), prop, fill = slope)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Share of sampling points", fill = "Slope",
       title = "Habitat classes at sampling points") +
  theme_minimal()
ggsave(file.path(out_dir, "fig_habitat_composition.png"), p_hab, width = 8, height = 5, dpi = 300)
print(p_hab)

priority_summary <- points %>%
  filter(!is.na(priority)) %>%
  count(slope, priority)
print(priority_summary)

#Plant richness at each sampling point

richness_summary <- points %>%
  group_by(slope) %>%
  summarise(points = n(), mean = mean(richness), sd = sd(richness),
            median = median(richness), max = max(richness), .groups = "drop")
print(richness_summary)

print(wilcox.test(richness ~ slope, data = points, exact = FALSE))

p_rich <- ggplot(points, aes(slope, richness, colour = slope)) +
  geom_boxplot(outlier.shape = NA, fill = NA) +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(x = NULL, y = "Species per sampling point", title = "Plant richness per point") +
  theme_minimal() + theme(legend.position = "none")
ggsave(file.path(out_dir, "fig_richness_per_point.png"), p_rich, width = 5, height = 5, dpi = 300)
print(p_rich)

sp_by_point <- function(s) {
  veg %>%
    filter(slope == s, !is.na(species)) %>%
    group_by(point_id) %>%
    summarise(sp = list(unique(species)), .groups = "drop") %>%
    pull(sp)
}

accumulate <- function(sp_list, n_perm = 500) {
  n <- length(sp_list)
  curves <- replicate(n_perm, {
    ord  <- sample(n)
    seen <- character(0)
    out  <- numeric(n)
    for (i in seq_len(n)) {
      seen   <- union(seen, sp_list[[ord[i]]])
      out[i] <- length(seen)
    }
    out
  })
  tibble(points = seq_len(n),
         mean = rowMeans(curves),
         lo   = apply(curves, 1, quantile, 0.025),
         hi   = apply(curves, 1, quantile, 0.975))
}

acc <- bind_rows(lapply(c("South", "North"), function(s) {
  accumulate(sp_by_point(s)) %>% mutate(slope = s)
}))

#Richness at equal effort = the smaller number of points

n_common <- acc %>% group_by(slope) %>% summarise(n = max(points)) %>% pull(n) %>% min()
richness_equal_effort <- acc %>% filter(points == n_common) %>% select(slope, points, mean, lo, hi)
print(richness_equal_effort)
write.csv(richness_equal_effort, file.path(out_dir, "richness_equal_effort.csv"), row.names = FALSE)

p_acc <- ggplot(acc, aes(points, mean, colour = slope, fill = slope)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2, colour = NA) +
  geom_line() +
  geom_vline(xintercept = n_common, linetype = "dashed") +
  labs(x = "Sampling points", y = "Cumulative species",
       title = "Species accumulation (dashed line = equal effort)") +
  theme_minimal()
ggsave(file.path(out_dir, "fig_species_accumulation.png"), p_acc, width = 7, height = 5, dpi = 300)
print(p_acc)

#Community composition and similarity

sp_sets <- veg %>%
  filter(!is.na(species)) %>%
  distinct(slope, species) %>%
  group_by(slope) %>%
  summarise(sp = list(species), .groups = "drop")
S <- sp_sets$sp[[which(sp_sets$slope == "South")]]
N <- sp_sets$sp[[which(sp_sets$slope == "North")]]
cat("Species: South =", length(S), "| North =", length(N),
    "| shared =", length(intersect(S, N)),
    "| Jaccard =", round(length(intersect(S, N)) / length(union(S, N)), 2), "\n")
cat("Only on North:", paste(setdiff(N, S), collapse = ", "), "\n")

freq <- veg %>%
  filter(!is.na(species)) %>%
  distinct(slope, point_id, species) %>%
  count(slope, species) %>%
  left_join(points %>% count(slope, name = "total_points"), by = "slope") %>%
  mutate(pct_points = round(100 * n / total_points, 1)) %>%
  select(slope, species, pct_points) %>%
  pivot_wider(names_from = slope, values_from = pct_points, values_fill = 0) %>%
  arrange(desc(South + North))
print(freq, n = 30)
write.csv(freq, file.path(out_dir, "species_frequency_by_slope.csv"), row.names = FALSE)

cover <- veg %>%
  filter(!is.na(species), !is.na(cover_mid)) %>%
  group_by(slope, species) %>%
  summarise(mean_cover = round(mean(cover_mid), 1), n_points = n_distinct(point_id), .groups = "drop") %>%
  arrange(slope, desc(mean_cover))
write.csv(cover, file.path(out_dir, "species_cover_by_slope.csv"), row.names = FALSE)

#Pressures and rewilding-relevant indicators

indicators <- points %>%
  group_by(slope) %>%
  summarise(
    points = n(),
    rhododendron_pct       = round(100 * mean(rhododendron), 1),
    bracken_pct            = round(100 * mean(bracken), 1),
    herbivore_evidence_pct = round(100 * mean(herbivore_evidence), 1),
    native_woody_pct       = round(100 * mean(native_woody_present), 1),
    bog_indicator_pct      = round(100 * mean(bog_indicator_present), 1),
    .groups = "drop"
  )
print(indicators)
write.csv(indicators, file.path(out_dir, "indicators_by_slope.csv"), row.names = FALSE)
print(fisher.test(table(points$slope, points$rhododendron)))
herbivore_notes <- veg %>% filter(herbivore_note) %>% select(slope, habitat, species, notes)
write.csv(herbivore_notes, file.path(out_dir, "herbivore_notes.csv"), row.names = FALSE)

#Sampling point maps

p_map <- points %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  ggplot(aes(lon, lat, colour = habitat_class, shape = slope)) +
  geom_point(size = 3, alpha = 0.8) +
  coord_quickmap() +
  labs(x = "Longitude", y = "Latitude", colour = "Habitat", shape = "Slope",
       title = "Vegetation sampling points") +
  theme_minimal()
ggsave(file.path(out_dir, "fig_point_map.png"), p_map, width = 8, height = 6, dpi = 300)
print(p_map)

