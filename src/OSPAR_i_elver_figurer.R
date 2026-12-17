# ======================================================================
# OSPAR i elver – figurer og tabeller
# ======================================================================
# Kjøres fra mappen src/: data leses fra ../data, figurer og tabeller
# lagres i ../outputs, og pakkeversjonene hentes fra ../renv.lock.

# ----------------------------------------------------------------------
# Pakker
# ----------------------------------------------------------------------
# Pakkeversjonene er låst i renv.lock. Pakkene installeres i de låste
# versjonene i brukerens R-bibliotek.
if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
renv::restore(lockfile = "../renv.lock", library = .libPaths()[1], prompt = FALSE)

# Pakker som brukes. ggh4x brukes med ggh4x::funksjon og lastes ikke.
# rosm, prettymapr og raster trengs av ggspatial for å hente kartflisene
# fra Kartverket, og lastes automatisk av annotation_map_tile().
pakker <- c("ggplot2", "dplyr", "tidyr", "readr", "stringr", "forcats",
            "tibble", "sf", "ggspatial", "ggrepel", "ggforce", "patchwork")
invisible(lapply(pakker, library, character.only = TRUE))

# Lag mapper for figurer og tabeller dersom de ikke finnes
dir.create("../outputs/figurer", showWarnings = FALSE, recursive = TRUE)
dir.create("../outputs/tabeller", showWarnings = FALSE, recursive = TRUE)

# Standard størrelse og kvalitet for figurer
fig_width <- 10
fig_height <- 7
fig_dpi <- 600

# Farger for materialkategorier
material_colors <- c(
  "Plast" = "#D85127",
  "Metall" = "#D3D3D3",
  "Treverk (behandlet)" = "#9A826C",
  "Papir" = "#CCC393",
  "Gummi" = "#4A4A4A",
  "Keramikk" = "#DEDABA",
  "Sanitæravfall" = "#009A9A",
  "Tekstil" = "#0b6863",
  "Glass" = "#D7EEEE",
  "Medisinsk avfall" = "#0A4F4C"
)

# Farger for innsamlingsrunder (year_month). Legg til flere ved behov.
month_colors <- c("#009A9A", "#D85127", "#0A4F4C", "#CCC393")

# Svake bakgrunnsfarger for panelene, én per innsamlingsrunde (samme rekkefølge
# som month_colors: 1. runde lys turkis, 2. runde lys oransje, osv.)
bg_colors <- c("#E3F2F2", "#FBE9E3", "#E2ECEB", "#F6F4EA")

# Lager en farget bakgrunn bak hvert panel, ut fra hvilken runde panelet viser.
# Legges inn i ggplot FØR geom_col, slik at søylene/smultringene tegnes oppå.
panel_bakgrunn <- function(levels) {
  lapply(seq_along(levels), function(i) {
    geom_rect(
      data = tibble(year_month = factor(levels[i], levels = levels)),
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
      fill = bg_colors[i],
      inherit.aes = FALSE
    )
  })
}

# Felles tema for stolpediagrammer
theme_ospar <- theme_classic() +
  theme(
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16),
    plot.subtitle = element_text(size = 14),
    strip.text = element_text(size = 14, face = "bold"),
    strip.background = element_blank(),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    legend.position = "right",
    panel.grid = element_blank()
  )

# Felles tema for smultringdiagram
theme_ospar_donut <- theme_void() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 14, hjust = 0.5),
    strip.text = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    legend.position = "right"
  )

# ======================================================================
# Les inn data
# ======================================================================

df_raw <- read_csv2(
  "../data/data_ospar_elver_2026.csv",
  guess_max = 10000
)

df <- df_raw %>%
  mutate(
    river = recode(
      substr(river_segment, 1, 3),
      "AKE" = "Akerselva",
      "GLO" = "Glomma",
      "NID" = "Nidelva"
    ),

    # Oversettelse til norsk. Koden videre er basert på norske materialnavn.
    material_no = recode(
      material,
      "PLASTICS" = "Plast",
      "RUBBER" = "Gummi",
      "CLOTH" = "Tekstil",
      "PAPER" = "Papir",
      "WOOD (MACHINED)" = "Treverk (behandlet)",
      "METAL" = "Metall",
      "GLASS" = "Glass",
      "POTTERY" = "Keramikk",
      "SANITARY WASTE" = "Sanitæravfall",
      "MEDICAL WASTE" = "Medisinsk avfall",
      "PLASTIC PELLETS" = "Plastpellets"
    )
  ) %>%
  # Behold bare rader med gyldig segment, innsamlingsrunde og materiale
  filter(
    str_detect(river_segment, "^(AKE|GLO|NID)-"),
    str_detect(year_month, "^\\d{4}_[A-Za-z]{3}$"),
    material_no %in% c(names(material_colors), "Plastpellets")
  )

# Sorter year_month kronologisk (2026_May før 2026_Oct osv.)
month_levels <- df %>%
  distinct(year_month) %>%
  mutate(
    aar = as.integer(substr(year_month, 1, 4)),
    mnd = match(substr(year_month, 6, 8), month.abb)
  ) %>%
  arrange(aar, mnd) %>%
  pull(year_month)

# Norske månedsnavn i figurer og tabeller: "2026_May" -> "2026_mai"
mnd_norsk <- c(
  "jan", "feb", "mar", "apr", "mai", "jun",
  "jul", "aug", "sep", "okt", "nov", "des"
)
til_norsk <- function(x) {
  paste0(substr(x, 1, 5), mnd_norsk[match(substr(x, 6, 8), month.abb)])
}

df <- df %>%
  mutate(
    year_month = factor(
      til_norsk(as.character(year_month)),
      levels = til_norsk(month_levels)
    )
  )
month_levels <- til_norsk(month_levels)

# Kontroll: antall rader per segment og runde
count(df, river_segment, year_month) %>%
  pivot_wider(names_from = year_month, values_from = n)

# ======================================================================
# Materialrekkefølge
# ======================================================================

material_order <- df %>%
  filter(
    material_no != "Plastpellets",
    !is.na(total_count),
    total_count > 0
  ) %>%
  group_by(material_no) %>%
  summarise(total = sum(total_count), .groups = "drop") %>%
  arrange(desc(total)) %>%
  pull(material_no)

df <- df %>%
  mutate(
    material_no = factor(material_no, levels = c(material_order, "Plastpellets"))
  )

# ======================================================================
# Figur 1 – totalt antall per elvesegment
# ======================================================================

p1 <- df %>%
  group_by(river_segment, year_month) %>%
  summarise(
    total_count = sum(total_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  ggplot(
    aes(
      # Alfabetisk ovenfra og ned (AKE-01 øverst). 
      x = fct_rev(factor(river_segment)),
      y = total_count,
      fill = fct_rev(year_month)
    )
  ) +
  geom_col(
    position = position_dodge(width = 0.8, preserve = "single"),
    width = 0.75
  ) +
  coord_flip() +
   scale_fill_manual(
    values = setNames(month_colors[seq_along(month_levels)], month_levels)
  ) +
  guides(fill = guide_legend(reverse = TRUE)) +
  
  labs(
    x = "Elvesegment",
    y = "Antall gjenstander",
    fill = "Periode",
    title = "Totalt antall gjenstander per overvåkingssegment"
  ) +
  theme_ospar

p1

ggsave(
  file.path("../outputs/figurer", "antall_gjenstander_elvesegment.png"),
  plot = p1,
  width = 8,
  height = 6,
  dpi = 300
)

# ======================================================================
# Figur 2 – søppelsammensetning per segment
# ======================================================================

plot_segment <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river_segment, year_month, material_no) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop")

p2 <- ggplot(
  plot_segment,
  aes(x = river_segment, y = antall, fill = material_no)
) +
  panel_bakgrunn(month_levels) +   # farget bakgrunn per runde
  geom_col(width = 0.75) +
  facet_wrap(~ year_month) +
  scale_fill_manual(
    values = material_colors,
    breaks = material_order,
    drop = TRUE
  ) +
  labs(
    x = "Elvesegment-kode",
    y = "Antall gjenstander",
    fill = "Materiale",
    title = "Søppelsammensetning og mengde per elvesegment"
  ) +
  theme_ospar +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))

p2

ggsave(
  file.path("../outputs/figurer", "soppelsammensetning_segment.png"),
  plot = p2,
  width = fig_width,
  height = fig_height,
  units = "in",
  dpi = fig_dpi
)


plot_segment2 <- df %>%
  filter(material_no != "Plastpellets") %>%
  mutate(
    segment = str_extract(river_segment, "\\d+$"),
    runde   = factor(
      str_to_title(str_remove(year_month, "^\\d{4}_")),      # "2026_mai" -> "Mai"
      levels = str_to_title(str_remove(month_levels, "^\\d{4}_"))
    )
  ) %>%
  group_by(river, segment, runde, material_no) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  # Omvendt OSPAR-rekkefølge slik at Plast havner nederst i stabelen
  mutate(material_no = factor(material_no, levels = rev(material_order)))

# Kontroll: alle materialer skal finnes i material_order (ingen NA)
sum(is.na(plot_segment2$material_no))

# Figur
p2b <- ggplot(plot_segment2, aes(x = runde, y = antall, fill = material_no)) +
  geom_col(aes(alpha = runde), width = 1, colour = "white", linewidth = 0.2) +
  scale_alpha_manual(values = c(1, 0.5), name = "Sesong") +
  guides(alpha = guide_legend(override.aes = list(fill = "grey30"))) +
  ggh4x::facet_nested(
    ~ river + segment,
    nest_line = element_line(colour = "grey40")
  ) +
  scale_fill_manual(
    values = material_colors,
    breaks = material_order,   # legendens rekkefølge, med Plast øverst
    drop   = TRUE
  ) +
  scale_x_discrete(expand = expansion(add = 1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(
    x = NULL,
    y = "Antall gjenstander",
    fill = "Materiale",
    title = "Søppelsammensetning og mengde per elvesegment og innsamlingsrunde"
  ) +
  theme_ospar +
  theme(
    strip.background = element_blank(),
    strip.text       = element_text(face = "bold"),
    panel.spacing.x  = unit(1.5, "lines"),
    axis.ticks.x     = element_blank(),
    axis.text.x      = element_text(angle=90, vjust=0.5)
  )




# ======================================================================
# Figur 3 – søppelsammensetning per elv
# ======================================================================

plot_river <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river, year_month, material_no) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop")

p3 <- ggplot(
  plot_river,
  aes(x = river, y = antall, fill = material_no)
) +
  panel_bakgrunn(month_levels) +   # farget bakgrunn per runde
  geom_col(width = 0.75) +
  facet_wrap(~ year_month) +
  scale_fill_manual(
    values = material_colors,
    breaks = material_order,
    drop = TRUE
  ) +
  labs(
    x = "",
    y = "Antall gjenstander",
    fill = "Materiale",
    title = "Søppelsammensetning og mengde per elv"
  ) +
  theme_ospar

p3

ggsave(
  file.path("../outputs/figurer", "soppelsammensetning_elv.png"),
  plot = p3,
  width = fig_width,
  height = fig_height,
  units = "in",
  dpi = fig_dpi
)

# ==============
# Figur 3
# ==============
# # Panel a: samlet per elv, samme oppsett som panel b
plot_river2 <- df %>%
  filter(material_no != "Plastpellets") %>%
  mutate(
    runde = factor(
      str_to_title(str_remove(year_month, "^\\d{4}_")),
      levels = str_to_title(str_remove(month_levels, "^\\d{4}_"))
    )
  ) %>%
  group_by(river, runde, material_no) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  mutate(material_no = factor(material_no, levels = rev(material_order)))

# Visningsnavn for innsamlingsrundene
runde_navn <- c(Mai = "vår (mai)", Okt = "høst (okt)")

p3b <- ggplot(plot_river2, aes(x = river, y = antall, fill = material_no)) +
  geom_col(aes(alpha = runde), width = 0.75, colour = "white", linewidth = 0.2) +
  scale_alpha_manual(values = c(1, 0.5), name = "Sesong") +
  guides(alpha = "none") +
  facet_wrap(~ runde, nrow = 1, labeller = as_labeller(runde_navn)) +
  scale_fill_manual(
    values = material_colors,
    breaks = material_order,
    drop   = TRUE
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Antall gjenstander", fill = "Materiale") +
  theme_ospar +
  theme(
    strip.background = element_blank(),
    strip.text       = element_text(face = "bold"),
    panel.spacing.x  = unit(1.5, "lines"),
    axis.ticks.x     = element_blank()
  )

# Kombinert figur: a over b, felles legende
p_komb <- (p3b / (p2b + labs(title = NULL))) +
  plot_layout(heights = c(0.6, 1), guides = "collect") +
  plot_annotation(
    tag_levels = "a",
    title = "Søppelsammensetning og mengde per elv (a) og per elvesegment (b)"
  ) &
  theme(
    plot.tag        = element_text(face = "bold"),
    legend.position = "bottom",
    legend.box      = "horizontal"
  ) &
  guides(fill = guide_legend(nrow = 2, reverse = FALSE),
         alpha = guide_legend(nrow = 2))
p_komb

ggsave(file.path("../outputs/figurer", "soppelsammensetning_elv_segment_kombinert.png"),
  plot = p_komb,
  width = 10, height = 10, units = "in", dpi = fig_dpi
)


# ======================================================================
# Figur 4 – materialsammensetning per elv som smultringdiagram
# ======================================================================

donut_data <- df %>%
  filter(
    material_no != "Plastpellets",
    !is.na(total_count),
    total_count > 0
  ) %>%
  group_by(river, year_month, material_no) %>%
  summarise(antall = sum(total_count), .groups = "drop") %>%
  group_by(river, year_month) %>%
  mutate(prosent = antall / sum(antall)) %>%
  ungroup() %>%
  mutate(material_no = factor(material_no, levels = material_order))

p4 <- ggplot(
  donut_data,
  aes(x = 2, y = prosent, fill = material_no)
) +
  panel_bakgrunn(month_levels) +   # farget bakgrunn per runde
  geom_col(width = 1, color = "white", linewidth = 0.5) +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +   # 2.5 -> 2.9 gir en farget ring rundt smultringen
  facet_grid(year_month ~ river, switch = "y") +  # rader = innsamling, kolonner = elv
  scale_fill_manual(
    values = material_colors,
    breaks = material_order,
    drop = TRUE
  ) +
  labs(
    fill = "Materiale",
    title = "Materialsammensetning av innsamlet forsøpling per elv",
    subtitle = paste(
      "OSPAR elveovervåking,",
      paste(levels(df$year_month), collapse = " og ")
    )
  ) +
  theme_ospar_donut

p4

ggsave(
  file.path("../outputs/figurer", "materialsammensetning_per_elv_smultring.png"),
  plot = p4,
  width = fig_width,
  height = fig_height,
  units = "in",
  dpi = fig_dpi
)

# ======================================================================
# Figur 5 - topp gjenstander per elv
# ======================================================================

topp_n <- 5   # topp per elv og runde; unionen av begge rundene vises

runde_navn <- c(Mai = "vår (mai)", Okt = "høst (okt)")

# Andel per gjenstand, elv og runde, med nuller for fraværende gjenstander
item_elv <- df %>%
  filter(material_no != "Plastpellets") %>%
  mutate(runde = factor(str_to_title(str_remove(year_month, "^\\d{4}_")),
                        levels = c("Mai", "Okt"))) %>%
  group_by(river, runde, ospar_id, litter_type, material_no) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  complete(nesting(ospar_id, litter_type, material_no), river, runde,
           fill = list(antall = 0)) %>%
  group_by(river, runde) %>%
  mutate(n_total = sum(antall),
         andel   = 100 * antall / n_total) %>%
  ungroup()

# Velg topp-gjenstander per elv (union av vår og høst)
topp_valg <- item_elv %>%
  filter(antall > 0) %>%
  group_by(river, runde) %>%
  slice_max(antall, n = topp_n, with_ties = FALSE) %>%
  ungroup() %>%
  distinct(river, ospar_id)

lolli_elv <- item_elv %>%
  semi_join(topp_valg, by = c("river", "ospar_id")) %>%
  group_by(river, ospar_id) %>%
  mutate(sortering = sum(andel[runde == "Okt"]) + sum(andel[runde == "Mai"]) / 1000) %>%
  ungroup() %>%
  mutate(
    navn = litter_type %>%
      str_remove("\\s*\\(please spec.*$") %>%
      str_squish(),
    etikett = str_wrap(paste0(navn, " (", ospar_id, ")"), width = 40),
    # Sorter etikettene innenfor hver elv: elvenavnet legges til bak "___"
    # slik at samme gjenstand kan ha ulik plassering i hver elv
    etikett = reorder(paste(etikett, river, sep = "___"), sortering)
  )

# Antall gjenstander per panel, vises nederst til høyre
n_lab <- item_elv %>% distinct(river, runde, n_total)

p_topp_elv <- ggplot(lolli_elv, aes(x = andel, y = etikett)) +
  geom_segment(aes(x = 0, xend = andel, yend = etikett),
               colour = "grey60", linewidth = 1) +
  geom_point(aes(fill = material_no), shape = 21, size = 5, colour = "grey25") +
  geom_text(
    data = filter(lolli_elv, andel > 0),
    aes(label = paste0(format(round(andel, 1), nsmall = 1, decimal.mark = ","), " %")),
    hjust = -0.35, size = 3, colour = "grey20"
  ) +
  geom_text(data = n_lab,
            aes(x = Inf, y = -Inf, label = paste0("n = ", n_total)),
            hjust = 1.1, vjust = -0.6, size = 3, inherit.aes = FALSE) +
  scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +   # fjern "___elv" fra etikettene
  facet_grid(river ~ runde, scales = "free_y", space = "free_y",
             labeller = labeller(runde = runde_navn)) +
  scale_fill_manual(values = material_colors, breaks = material_order, drop = TRUE) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "Andel av antall gjenstander (%)", y = NULL, fill = "Materiale") +
  theme_ospar +
  theme(
    strip.background = element_blank(),
    strip.text       = element_text(face = "bold"),
    strip.text.y     = element_text(angle = 90),
    axis.text.y      = element_text(size = 10),
    axis.text.x      = element_text(size = 11),
    panel.spacing.y  = unit(1, "lines"),
    legend.position  = "bottom"
  )

p_topp_elv

ggsave(file.path("../outputs/figurer", "topp_gjenstander_elv_runde.png"),
       plot = p_topp_elv, width = 8, height = 10, units = "in", dpi = fig_dpi)

# ======================================================================
# Tabell – prosentfordeling av materialer, alle elver samlet
# ======================================================================

# Per innsamlingsrunde
material_percent_month <- df %>%
  filter(
    material_no != "Plastpellets",
    !is.na(total_count),
    total_count > 0
  ) %>%
  group_by(year_month, material_no) %>%
  summarise(antall = sum(total_count), .groups = "drop") %>%
  group_by(year_month) %>%
  mutate(prosent = antall / sum(antall) * 100) %>%
  ungroup()

# Alle runder samlet
material_percent_total <- material_percent_month %>%
  group_by(material_no) %>%
  summarise(antall = sum(antall), .groups = "drop") %>%
  mutate(
    prosent = antall / sum(antall) * 100,
    year_month = "Totalt"
  )

# Bred tabell: én kolonne for antall og én for prosent per runde
material_tabell <- bind_rows(
  material_percent_month %>% mutate(year_month = as.character(year_month)),
  material_percent_total
) %>%
  mutate(
    prosent = round(prosent, 1),
    year_month = factor(year_month, levels = c(month_levels, "Totalt"))
  ) %>%
  arrange(year_month) %>%
  pivot_wider(
    names_from = year_month,
    values_from = c(antall, prosent),
    names_glue = "{.value}_{year_month}",
    names_vary = "slowest",
    values_fill = 0
  ) %>%
  arrange(match(material_no, material_order)) %>%
  rename(Materiale = material_no)

material_tabell

# Eksporter til csv (semikolon og desimalkomma, åpnes riktig i norsk Excel)
write_csv2(
  material_tabell,
  file.path("../outputs/tabeller", "materialsammensetning_total.csv")
)

# ======================================================================
# Tabell – oppsummering per elvesegment (mai og oktober samlet)
# ======================================================================

# Vekt: står på egne "Total weight"-rader (én per segment og runde),
# som er filtrert bort fra df. Hentes derfor fra rådataene.
vekt_segment <- df_raw %>%
  mutate(
    river_segment = str_replace(river_segment, "^Glomma", "GLO"),
    # "1,322 kg" -> 1.322 (desimalkomma og enhet i cellen)
    vekt_kg = parse_number(str_replace(as.character(total_weight), ",", "."))
  ) %>%
  filter(str_detect(river_segment, "^(AKE|GLO|NID)-")) %>%
  group_by(river_segment) %>%
  summarise(vekt_kg = sum(vekt_kg, na.rm = TRUE), .groups = "drop")

# Antall gjenstander per segment
antall_segment <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river, river_segment) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop")

# Dominerende materiale (flest gjenstander) og andel av segmentets total
dominerende_materiale <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river_segment, material_no) %>%
  summarise(n = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  group_by(river_segment) %>%
  mutate(andel = n / sum(n) * 100) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(river_segment, dom_materiale = material_no, dom_andel = andel)

# Vanligste gjenstandstype (OSPAR-kategori)
dominerende_type <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river_segment, litter_type) %>%
  summarise(n = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  group_by(river_segment) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(river_segment, dom_type = litter_type, dom_type_n = n)

segment_tabell <- antall_segment %>%
  left_join(vekt_segment, by = "river_segment") %>%
  left_join(dominerende_materiale, by = "river_segment") %>%
  left_join(dominerende_type, by = "river_segment") %>%
  arrange(river_segment) %>%
  transmute(
    Elv = river,
    Elvesegment = river_segment,
    `Antall gjenstander` = antall,
    `Vekt (kg)` = round(vekt_kg, 2),
    `Dominerende materiale` = as.character(dom_materiale),
    `Andel av antall (%)` = round(dom_andel, 1),
    `Vanligste gjenstandstype` = dom_type,
    `Antall av typen` = dom_type_n
  )

segment_tabell

write_csv2(
  segment_tabell,
  file.path("../outputs/tabeller", "oppsummering_elvesegment.csv")
)

# ======================================================================
# Oppsummeringsfigur til sammendrag
# ======================================================================

# Figurstørrelse (cm): full bredde på liggende A4 med 2 cm marger,
# høyden gir ca. 2,5 cm til figurtekst i Word
fig_b <- 25.7
fig_h <- 14.5

kartverket_url <- "https://cache.kartverket.no/v1/wmts/1.0.0/topograatone/default/webmercator/${z}/${y}/${x}.png"

elv_farger   <- c(Akerselva = "#2C5F9E", Glomma = "#B2387A", Nidelva = "#6A994E")
seksjon_fyll <- "grey96"   # bakgrunn for de tre seksjonene

# --- Koordinater og kartvinduer -------------------------------------------
koord <- tribble(
  ~segment_navn,  ~start_n,   ~start_e,  ~stopp_n,   ~stopp_e,
  "Akerselva-01", 6643908.72, 598057.41, 6643818.77, 598026.72,
  "Akerselva-02", 6644822.40, 598119.78, 6644729.05, 598093.52,
  "Akerselva-03", 6646592.47, 598610.88, 6646506.62, 598644.17,
  "Glomma-01",    6566533.45, 612942.24, 6566490.70, 612859.09,
  "Glomma-02",    6640189.18, 619593.87, 6640094.37, 619616.86,
  "Glomma-03",    6644507.50, 620825.76, 6644426.84, 620769.50,
  "Nidelva-01",   7033658.49, 569189.95, 7033607.12, 569275.57,
  "Nidelva-02",   7031787.59, 569404.92, 7031868.41, 569351.80,
  "Nidelva-03",   7030906.70, 569387.96, 7031003.47, 569370.02
) %>%
  mutate(
    river_segment = paste0(toupper(substr(segment_navn, 1, 3)), "-",
                           str_extract(segment_navn, "\\d+$")),
    river    = str_remove(segment_navn, "-\\d+$"),
    mid_n    = (start_n + stopp_n) / 2,
    mid_e    = (start_e + stopp_e) / 2,
    lengde_m = sqrt((stopp_n - start_n)^2 + (stopp_e - start_e)^2),
    vindu    = case_when(
      river_segment == "GLO-01" ~ "Glomma sør",
      river == "Glomma"         ~ "Glomma nord",
      TRUE                      ~ river
    )
  )

halv <- 2600   # halv vindusbredde i meter (vinduene er 5,2 x 5,2 km)

# Forskyvning av enkeltvinduer (meter), f.eks. for å gi plass til nøkkelen
forskyvning <- tribble(
  ~vindu,       ~dx,  ~dy,
  "Glomma sør",  700, -500    # vinduet flyttes øst og sør -> smultringen havner oppe til venstre
)

vinduer <- koord %>%
  group_by(vindu, river) %>%
  summarise(cx = (min(mid_e) + max(mid_e)) / 2,
            cy = (min(mid_n) + max(mid_n)) / 2, .groups = "drop") %>%
  left_join(forskyvning, by = "vindu") %>%
  mutate(cx = cx + coalesce(dx, 0),
         cy = cy + coalesce(dy, 0)) %>%
  select(-dx, -dy)

# --- Oppsummeringer ----------------------------------------------------

# Antall per segment og runde (plastpellets holdes utenfor, som i tabell-segment)
antall_runde <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river, river_segment, year_month) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop")

# Vekt per segment og runde, fra "Total weight"-radene i rådataene
vekt_runde <- df_raw %>%
  mutate(
    river_segment = str_replace(river_segment, "^Glomma", "GLO"),
    vekt_kg = parse_number(str_replace(as.character(total_weight), ",", "."))
  ) %>%
  filter(str_detect(river_segment, "^(AKE|GLO|NID)-"), !is.na(vekt_kg)) %>%
  mutate(year_month = factor(til_norsk(as.character(year_month)),
                             levels = month_levels)) %>%
  group_by(river_segment, year_month) %>%
  summarise(vekt_kg = sum(vekt_kg), .groups = "drop")

seg_runde <- antall_runde %>%
  left_join(vekt_runde, by = c("river_segment", "year_month"))

# --- Smultringer: materialsammensetning i oktober -------------------------
r_maks <- 560  # radius (m) for segmentet med flest gjenstander i oktober

donut_df <- df %>%
  filter(material_no != "Plastpellets", year_month == month_levels[2]) %>%
  group_by(river_segment, material_no) %>%
  summarise(n = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  filter(n > 0) %>%
  mutate(material_no = factor(material_no, levels = material_order)) %>%
  arrange(river_segment, material_no) %>%
  group_by(river_segment) %>%
  mutate(n_seg = sum(n),
         slutt = 2 * pi * cumsum(n) / n_seg,
         start = lag(slutt, default = 0)) %>%
  ungroup() %>%
  left_join(select(koord, river_segment, river, vindu, mid_e, mid_n),
            by = "river_segment")

n_maks     <- max(donut_df$n_seg)
donut_df   <- donut_df %>% mutate(r = r_maks * sqrt(n_seg / n_maks), r0 = 0.35 * r)
mat_i_bruk <- intersect(material_order, as.character(unique(donut_df$material_no)))

# Kodeetiketter ved smultringene, på siden bort fra vindusmidten
etiketter <- koord %>%
  left_join(distinct(donut_df, river_segment, r, n_seg), by = "river_segment") %>%
  left_join(select(vinduer, vindu, cx), by = "vindu") %>%
  mutate(side    = if_else(mid_e >= cx, 1, -1),
         etikett = paste0(river_segment, "\nn = ", n_seg))

# --- Stolpediagram: antall og vekt per segment og runde -------------------
lag_stolper <- function(v, n_rader = 3) {
  farge <- elv_farger[[filter(vinduer, vindu == v)$river]]

  dat <- seg_runde %>%
    left_join(select(koord, river_segment, vindu), by = "river_segment") %>%
    filter(vindu == v) %>%
    mutate(runde = factor(str_to_title(str_remove(year_month, "^\\d{4}_")),
                          levels = c("Okt", "Mai"))) %>%       # Mai øverst i paret
    pivot_longer(c(antall, vekt_kg), names_to = "maal", values_to = "verdi") %>%
    mutate(
      maal  = factor(if_else(maal == "antall", "Antall", "Vekt (kg)"),
                     levels = c("Antall", "Vekt (kg)")),
      label = if_else(maal == "Antall",
                      formatC(verdi, format = "d", big.mark = " "),
                      formatC(verdi, format = "f", digits = 1, decimal.mark = ","))
    )

  # Fyll opp med tomme rader slik at alle stolpediagram har like mange rader
  segs  <- sort(unique(dat$river_segment))
  tomme <- strrep(" ", seq_len(n_rader - length(segs)))
  rader <- c(segs, tomme)

  ggplot(dat, aes(x = verdi, y = river_segment, group = runde)) +
    geom_col(aes(alpha = runde), fill = farge, width = 0.8,
             position = position_dodge(width = 0.8)) +
    geom_text(aes(label = label), position = position_dodge(width = 0.8),
              hjust = -0.15, size = 1.8) +
    facet_wrap(~ maal, scales = "free_x") +
    scale_alpha_manual(values = c(Mai = 1, Okt = 0.45), guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.45))) +
    scale_y_discrete(limits = rev(rader), drop = FALSE) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 6.5) +
    theme(
      panel.grid  = element_blank(),
      axis.text.x = element_blank(),
      axis.text.y = element_text(face = "bold"),
      strip.text  = element_text(face = "bold", hjust = 0),
      plot.margin = margin(2, 2, 2, 2)
    )
}

# --- Heatmap: vanligste gjenstander i oktober -----------------------------
topp_heat_okt <- 20

heat_okt <- df %>%
  filter(material_no != "Plastpellets", year_month == month_levels[2]) %>%
  group_by(river, river_segment, ospar_id, material_no) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  complete(nesting(ospar_id, material_no), nesting(river, river_segment),
           fill = list(antall = 0)) %>%
  group_by(river_segment) %>%
  mutate(n_okt = sum(antall), andel = 100 * antall / n_okt) %>%
  ungroup()

# Topp-gjenstander etter gjennomsnittlig andel; gruppert etter materiale.
# Nederste rad ("n") brukes til antall gjenstander per segment.
topp_okt <- heat_okt %>%
  group_by(ospar_id, material_no) %>%
  summarise(snitt = mean(andel), .groups = "drop") %>%
  slice_max(snitt, n = topp_heat_okt, with_ties = FALSE) %>%
  mutate(material_no = factor(material_no, levels = material_order)) %>%
  arrange(material_no, desc(snitt))

rad_niva <- c("n", rev(topp_okt$ospar_id))
topp_okt <- topp_okt %>% mutate(rad = factor(ospar_id, levels = rad_niva))

heat_plot <- heat_okt %>%
  inner_join(select(topp_okt, ospar_id, rad), by = "ospar_id") %>%
  mutate(
    river       = factor(river, levels = names(elv_farger)),
    kolonne     = str_extract(river_segment, "\\d+$"),
    andel_vis   = if_else(antall > 0, andel, NA_real_),
    tekst_farge = if_else(andel > 30, "white", "grey15")
  )

# n-raden nederst
n_rad <- heat_plot %>%
  distinct(river, kolonne, n_okt) %>%
  mutate(rad = factor("n", levels = rad_niva))

# Materialgrupper: én farget stolpe per materiale, på tvers av radene
grupper <- topp_okt %>%
  mutate(idx = as.integer(rad)) %>%
  group_by(material_no) %>%
  summarise(ymin = min(idx) - 0.42, ymax = max(idx) + 0.42, .groups = "drop") %>%
  mutate(farge = unname(material_colors[as.character(material_no)]))

p_ind <- ggplot() +
  geom_blank(data = tibble(rad = factor(rad_niva, levels = rad_niva)),
             aes(x = 1, y = rad)) +
  geom_rect(data = grupper,
            aes(xmin = 0.6, xmax = 1, ymin = ymin, ymax = ymax, fill = farge),
            colour = "grey55", linewidth = 0.15) +
  scale_fill_identity() +
  scale_x_continuous(limits = c(0.5, 1.1), expand = c(0, 0)) +
  scale_y_discrete(limits = rad_niva) +
  coord_cartesian(ylim = c(0.5, length(rad_niva) + 0.5), expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_void(base_size = 6.5) +
  theme(axis.text.y     = element_text(size = 6, hjust = 1, margin = margin(r = 2)),
        plot.background = element_blank(),
        plot.margin     = margin(2, 0, 2, 2))

p_heat <- ggplot(heat_plot, aes(x = kolonne, y = rad)) +
  geom_tile(aes(fill = andel_vis), colour = seksjon_fyll, linewidth = 0.4) +
  geom_text(data = filter(heat_plot, andel >= 10),
            aes(label = round(andel), colour = tekst_farge), size = 1.6) +
  geom_text(data = n_rad, aes(label = n_okt), size = 1.7, colour = "grey30") +
  scale_colour_identity() +
  scale_fill_gradient(
    low = "#ABD7D8", high = "#0b6863", transform = "sqrt",
    breaks = c(5, 25, 50), na.value = "white", name = "Andel av antall (%)",
    guide = guide_colourbar(barwidth = unit(2.5, "cm"), barheight = unit(0.2, "cm"),
                            title.position = "top")
  ) +
  ggh4x::facet_grid2(
    . ~ river, scales = "free_x", space = "free_x",
    strip = ggh4x::strip_themed(
      text_x = ggh4x::elem_list_text(colour = unname(elv_farger),
                                     face   = rep("bold", 3),
                                     size   = rep(6.5, 3))
    )
  ) +
  scale_x_discrete(expand = c(0, 0), position = "top") +   # segmentnr. øverst
  scale_y_discrete(limits = rad_niva) +
  coord_cartesian(ylim = c(0.5, length(rad_niva) + 0.5), expand = FALSE) +
  labs(title = "Vanligste gjenstander i oktober\n(OSPAR-kode)", x = NULL, y = NULL) +
  theme_minimal(base_size = 6.5) +
  theme(
    panel.grid          = element_blank(),
    axis.ticks          = element_blank(),
    axis.text.y         = element_blank(),
    axis.text.x.top     = element_text(size = 5.5),
    strip.placement     = "outside",        # elvenavn over segmentnumrene
    panel.spacing.x     = unit(0.15, "lines"),
    plot.title          = element_text(face = "bold", size = 7.5),
    plot.title.position = "plot",
    plot.background     = element_blank(),  # lar seksjonsbakgrunnen synes
    legend.background   = element_blank(),
    legend.position     = "bottom",
    legend.title        = element_text(size = 6.5, face = "bold"),
    legend.text         = element_text(size = 6),
    plot.margin         = margin(2, 2, 2, 0)
  )

# --- Oversiktskart (med tegnforklaringen for kartene) ---------------------
vinduer_sf <- st_as_sf(vinduer, coords = c("cx", "cy"), crs = 25832)

# Usynlige punkter som bare finnes for å lage tegnforklaringen
legende_mat <- tibble(x = 560000, y = 6800000,
                      material_no = factor(mat_i_bruk, levels = mat_i_bruk))
legende_runde <- tibble(x = 560000, y = 6800000,
                        runde = factor(c("Mai", "Okt"), levels = c("Mai", "Okt")))

p_hoved <- ggplot() +
  annotation_map_tile(type = kartverket_url, zoomin = 0, progress = "none",
                      cachedir = "../kartcache") +
  # Fylte firkanter i elvefargen med hvit kant
  geom_sf(data = vinduer_sf, aes(colour = river), shape = 15, size = 3.5) +
  geom_sf(data = vinduer_sf, shape = 0, size = 3.5, colour = "white", stroke = 0.7) +
  geom_text_repel(data = vinduer_sf,
                  aes(geometry = geometry, label = vindu, colour = river),
                  stat = "sf_coordinates", size = 3.0, fontface = "bold",
                  bg.colour = "white", bg.r = 0.2,
                  box.padding = 0.6, min.segment.length = 0, seed = 1) +
  geom_point(data = legende_mat, aes(x = x, y = y, fill = material_no),
             shape = 22, size = 0, stroke = 0, colour = NA) +
  geom_point(data = legende_runde, aes(x = x, y = y, alpha = runde),
             shape = 22, size = 0, stroke = 0, colour = NA, fill = "grey35") +
  scale_colour_manual(values = elv_farger, guide = "none") +
  scale_fill_manual(values = material_colors, limits = mat_i_bruk,
                    name = "Materiale (smultringer, oktober)") +
  scale_alpha_manual(values = c(Mai = 1, Okt = 0.45), labels = runde_navn,
                     name = "Innsamling (stolper)") +
  guides(
    fill  = guide_legend(ncol = 2, order = 1, override.aes = list(size = 3.5)),
    alpha = guide_legend(nrow = 1, order = 2,
                         override.aes = list(size = 3.5, fill = "grey35"))
  ) +
  annotation_scale(location = "tl", width_hint = 0.3, text_cex = 0.55,
                   height = unit(0.15, "cm")) +
  coord_sf(crs = 25832, xlim = c(400000, 720000), ylim = c(6540000, 7080000),
           expand = FALSE, datum = NA) +
  theme_void() +
  theme(
    panel.border          = element_rect(fill = NA, colour = "grey50"),
    legend.position       = "bottom",
    legend.box            = "vertical",
    legend.box.just       = "left",
    legend.title          = element_text(face = "bold", size = 7),
    legend.text           = element_text(size = 6.5),
    legend.title.position = "top",
    legend.key.size       = unit(0.32, "cm"),
    legend.spacing.y      = unit(0.1, "cm"),
    plot.margin           = margin(4, 4, 4, 4)
  )

# --- Detaljkart -----------------------------------------------------------
lag_detalj <- function(v) {
  sen   <- filter(vinduer, vindu == v)
  dn    <- filter(donut_df, vindu == v)
  ringe <- distinct(dn, river_segment, river, mid_e, mid_n, r)
  etk   <- filter(etiketter, vindu == v)
  farge <- elv_farger[[sen$river]]

  p <- ggplot() +
    annotation_map_tile(type = kartverket_url, zoomin = 0, progress = "none",
                        cachedir = "../kartcache") +
    geom_circle(data = ringe, aes(x0 = mid_e, y0 = mid_n, r = r + 35),
                colour = farge, fill = "white", linewidth = 0.6) +
    geom_arc_bar(data = dn, aes(x0 = mid_e, y0 = mid_n, r0 = r0, r = r,
                                start = start, end = slutt, fill = material_no),
                 colour = "white", linewidth = 0.1) +
    geom_label(data = etk,
               aes(x = mid_e + side * (r + 130), y = mid_n, label = etikett,
                   hjust = if_else(side > 0, 0, 1)),
               size = 2.1, lineheight = 0.9, fill = alpha("white", 0.85),
               linewidth = 0, label.padding = unit(0.1, "lines")) +
    scale_fill_manual(values = material_colors, limits = mat_i_bruk, guide = "none") +
    coord_sf(crs = 25832, xlim = sen$cx + c(-halv, halv), ylim = sen$cy + c(-halv, halv),
             expand = FALSE, datum = NA) +
    labs(title = v) +
    theme_void() +
    theme(plot.title   = element_text(face = "bold", colour = farge, size = 9),
          panel.border = element_rect(fill = NA, colour = farge, linewidth = 0.9),
          plot.margin  = margin(2, 2, 2, 2))

  # Målestokk og størrelsesnøkkel bare i panelet med god plass
  # (alle detaljkart har samme målestokk)
  if (v == "Glomma sør") {
    nokkel <- tibble(n = c(20, 50, 150)) %>%
      mutate(r = r_maks * sqrt(n / n_maks))
    r_stor <- max(nokkel$r)
    x0     <- sen$cx + halv - r_stor - 900
    y_bunn <- sen$cy - halv + 450
    nokkel <- nokkel %>% mutate(y0 = y_bunn + r, ytopp = y0 + r)

    p <- p +
      annotation_scale(location = "bl", width_hint = 0.3, text_cex = 0.5,
                       height = unit(0.12, "cm")) +
      geom_circle(data = nokkel, aes(x0 = x0, y0 = y0, r = r),
                  colour = "grey30", fill = NA, linewidth = 0.3) +
      geom_segment(data = nokkel, aes(x = x0, xend = x0 + r_stor + 80,
                                      y = ytopp, yend = ytopp),
                   colour = "grey30", linewidth = 0.25) +
      geom_text(data = nokkel, aes(x = x0 + r_stor + 120, y = ytopp, label = n),
                hjust = 0, size = 1.8) +
      annotate("text", x = x0, y = y_bunn + 2 * r_stor + 300,
               label = "Antall gjenstander\n(oktober)",
               size = 1.9, fontface = "bold", lineheight = 0.9)
  }
  p
}

# --- Sammenstilling i tre seksjoner ---------------------------------------
blokk <- function(v) {
  lag_detalj(v) / lag_stolper(v) + plot_layout(heights = c(3, 1.2))
}

# Seksjon a og c får lys bakgrunn; b står på hvitt
seksjon <- function(p, fyll = seksjon_fyll) {
  wrap_elements(full = p) +
    theme(plot.background = element_rect(fill = fyll, colour = NA))
}

sek_a <- seksjon(p_hoved)

sek_b <- seksjon(
  wrap_plots(blokk("Nidelva"), blokk("Akerselva"),
             blokk("Glomma nord"), blokk("Glomma sør"), ncol = 2),
  fyll = "white"
)

sek_c <- seksjon(
  p_ind + p_heat +
    plot_layout(widths = c(0.1, 1)) +
    plot_annotation(theme = theme(
      plot.background = element_rect(fill = seksjon_fyll, colour = NA)
    ))
)

p_kart <- wrap_plots(
  sek_a, plot_spacer(), sek_b, plot_spacer(), sek_c,
  widths = c(0.8, 0.03, 1.25, 0.03, 0.75)
) +
  plot_annotation(
    tag_levels = "a",
    caption = "Bakgrunnskart: © Kartverket",
    theme = theme(plot.caption = element_text(size = 6))
  ) &
  theme(plot.tag = element_text(face = "bold", size = 10))

p_kart

ggsave(file.path("../outputs/figurer", "kart_segmenter.png"),
       plot = p_kart, width = fig_b, height = fig_h, units = "cm", dpi = fig_dpi)


# ===============
# Oppdatert segment-tabell til rapport med tall per sesong
# ==================

# Vekt: står på egne "Total weight"-rader (én per segment og runde),
# som er filtrert bort fra df. Hentes derfor fra rådataene.
vekt_segment <- df_raw %>%
  mutate(
    river_segment = str_replace(river_segment, "^Glomma", "GLO"),
    # "1,322 kg" -> 1.322 (desimalkomma og enhet i cellen)
    vekt_kg    = parse_number(str_replace(as.character(total_weight), ",", ".")),
    year_month = factor(til_norsk(as.character(year_month)), levels = month_levels)
  ) %>%
  filter(str_detect(river_segment, "^(AKE|GLO|NID)-"), !is.na(vekt_kg)) %>%
  group_by(river_segment, year_month) %>%
  summarise(vekt_kg = sum(vekt_kg), .groups = "drop")

# Antall gjenstander per segment og runde
antall_segment <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river, river_segment, year_month) %>%
  summarise(antall = sum(total_count, na.rm = TRUE), .groups = "drop")

# Dominerende materiale (flest gjenstander) og andel av segmentets total
dominerende_materiale <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river_segment, year_month, material_no) %>%
  summarise(n = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  group_by(river_segment, year_month) %>%
  mutate(andel = n / sum(n) * 100) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(river_segment, year_month, dom_materiale = material_no, dom_andel = andel)

# Vanligste gjenstandstype (OSPAR-kategori)
dominerende_type <- df %>%
  filter(material_no != "Plastpellets") %>%
  group_by(river_segment, year_month, litter_type) %>%
  summarise(n = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
  group_by(river_segment, year_month) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(river_segment, year_month, dom_type = litter_type, dom_type_n = n)

nokler <- c("river_segment", "year_month")

segment_tabell_runde <- antall_segment %>%
  left_join(vekt_segment,          by = nokler) %>%
  left_join(dominerende_materiale, by = nokler) %>%
  left_join(dominerende_type,      by = nokler) %>%
  arrange(year_month, river_segment) %>%
  transmute(
    year_month,
    Elv = river,
    Elvesegment = river_segment,
    `Antall gjenstander` = antall,
    `Vekt (kg)` = round(vekt_kg, 2),
    `Dominerende materiale` = as.character(dom_materiale),
    `Andel av antall (%)` = round(dom_andel, 1),
    `Vanligste gjenstandstype` = dom_type,
    `Antall av typen` = dom_type_n
  )

# Del opp per runde
segment_tabell_var <- segment_tabell_runde %>%
  filter(year_month == month_levels[1]) %>%
  select(-year_month)

segment_tabell_host <- segment_tabell_runde %>%
  filter(year_month == month_levels[2]) %>%
  select(-year_month)
# 
# knitr::kable(segment_tabell_var,
#              caption = "Oppsummering per elvesegment, vår (mai) 2026",
#              format.args = list(decimal.mark = ","))
# 
# knitr::kable(segment_tabell_host,
#              caption = "Oppsummering per elvesegment, høst (oktober) 2026",
#              format.args = list(decimal.mark = ","))

# Eksport: én csv per runde (semikolon og desimalkomma for norsk Excel) ...
write_csv2(segment_tabell_var, file.path("../outputs/tabeller", "oppsummering_elvesegment_var.csv"))
write_csv2(segment_tabell_host, file.path("../outputs/tabeller","oppsummering_elvesegment_host.csv"))

           