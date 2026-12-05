############################################################
# Where did the extra electricity come from?
# Applied Data Wrangling and Visualisation (POL42540)
# Group project: R code
# Author: Group 4
# Date: 4 December 2026
#
# This script loads Ember's yearly electricity data, checks it,
# builds the tables, and produces every graph.
############################################################

# 0. Setup --------------------------------------------------

library(tidyverse)
library(rio)
library(ggrepel)

# Additional packages used later in the script are loaded in
# their respective sections.

# Folders for the graphs and tables
dir.create("figures", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)


# 1. Load and inspect the data ------------------------------

dat <- import("release_generation_yearly_global.csv")

# Loading and mutating data

dat <- dat |>
  mutate(`ISO 3 code` = case_when(
    `ISO 3 code` == "" ~ NA,
    .default = `ISO 3 code`
  ))

nrow(dat)
head(dat)

# Which electricity sources and areas are in the data?

dat |> count(`Electricity source`)
dat |> count(Area)


# Region lookup table ---------------------------------------

# Region lookup: order (World first, then by demand growth) and short labels.
# Regions = aggregate rows.
regions <- c("Africa", "Asia", "Europe", "Latin America and Caribbean",
             "Middle East", "North America", "Oceania", "World")

region_lookup <- dat |>
  filter(Area %in% regions) |>
  count(Area) |>
  mutate(
    area_order = case_match(
      Area,
      "World" ~ 1,
      "Asia" ~ 2,
      "Middle East" ~ 3,
      "Africa" ~ 4,
      "Latin America and Caribbean" ~ 5,
      "Oceania" ~ 6,
      "North America" ~ 7,
      "Europe" ~ 8
    ),
    area_label = case_when(
      Area == "Latin America and Caribbean" ~ "Latin America & Caribbean",
      .default = Area
    )
  ) |>
  select(area = Area, area_order, area_label)

# All 8 regions should be listed ideally.
region_lookup


# Graph 1: Electricity demand by region, indexed to 2000 = 100
# -----------------------------------------------------------
# Question: Electricity demand has grown at very different speeds across
# regions, which shapes how hard the energy transition is in each. This graph
# asks where demand has grown since 2000 and by how much, comparing regions
# of very different sizes on one scale.

# Data and checks

g1_data <- dat |>
  filter(Area %in% regions,
         `Electricity source` == "Demand",
         Year >= 2000) |>
  select(area = Area, year = Year, twh = `Generation (TWh)`)

# Index: demand in each year divided by demand in 2000.

demand_2000 <- g1_data |>
  filter(year == 2000) |>
  select(area, twh_2000 = twh)

g1_data <- g1_data |>
  left_join(demand_2000, by = "area") |>
  mutate(demand_index = 100 * twh / twh_2000)

last_year <- max(g1_data$year)

# Every region should have one row per year and no NAs.
g1_data |>
  group_by(area) |>
  summarise(
    years = n(),
    first = min(year),
    last = max(year),
    missing = sum(is.na(twh)),
    demand_first_TWh = round(twh[year == 2000]),
    demand_last_TWh = round(twh[year == last_year]),
    index_last = round(demand_index[year == last_year])
  )

# Graph

# Using colour-blind-friendly colours.
region_cols <- c("Africa"                      = "#E69F00",
                 "Asia"                        = "#D55E00",
                 "Europe"                      = "#0072B2",
                 "Latin America and Caribbean" = "#009E73",
                 "Middle East"                 = "#999933",
                 "North America"               = "#CC79A7",
                 "Oceania"                     = "#56B4E9",
                 "World"                       = "#000000")

# Name + index value written at the end of each line.

g1_labels <- g1_data |>
  filter(year == last_year) |>
  left_join(region_lookup, by = "area") |>
  mutate(label = paste0(area_label, "  ", round(demand_index)))

g1 <- ggplot(g1_data, aes(x = year, y = demand_index, colour = area)) +
  geom_hline(yintercept = 100, colour = "grey60", linewidth = 0.4) +
  geom_line(aes(linewidth = area == "World")) +
  geom_text_repel(data = g1_labels,
                  aes(label = label),
                  hjust = 0, nudge_x = 0.6, direction = "y", size = 3.3,
                  segment.colour = "grey70", segment.size = 0.3,
                  xlim = c(last_year + 0.5, NA), seed = 1) +
  scale_colour_manual(values = region_cols, guide = "none") +
  scale_linewidth_manual(values = c(`FALSE` = 0.8, `TRUE` = 1.5), guide = "none") +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2025),
                     expand = expansion(mult = c(0.01, 0.40))) +
  coord_cartesian(clip = "off") +
  labs(
    title = "How electricity demand has changed since 2000, by region",
    subtitle = "Electricity demand, index (2000 = 100). 200 = demand has doubled since 2000.",
    x = NULL,
    y = "Demand index (2000 = 100)",
    caption = paste0("Data: Ember Yearly Electricity Data. Regional and world ",
                     "totals include Ember's estimates for countries with ",
                     "missing data;\n", last_year,
                     " values are partly estimated from monthly data.")
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_text(face = "bold", size = rel(1.25)),
    plot.subtitle = element_text(colour = "grey25", margin = margin(b = 10)),
    plot.caption  = element_text(colour = "grey40", hjust = 0, size = rel(0.8)),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.margin = margin(10, 15, 10, 10)
  )

print(g1)

ggsave(g1, filename = "figures/g1_demand_index_by_region.pdf",
       width = 8, height = 5)


# Graph 2: Where did the extra electricity come from?
# ---------------------------------------------------
# Question: Growing renewables does not by itself mean fossil fuels are being
# replaced: they may simply be adding to supply. This graph asks which sources
# met the change in demand in each region over two equal periods (2005-2015 and
# 2015-2025), and whether fossil generation grew or shrank.
#
# For each region and the World, this calculates the change in generation by
# source between the start and end of two 10-year periods, plus net imports.
# Because Demand = Total generation + Net imports, the coloured pieces add up
# to the change in demand. Numbers inside the bars show each source's change.

# Data and checks

# No overlaps between other renewable sources.
g2_sources <- c("Wind and solar", "Hydro, bioenergy and other renewables",
                "Nuclear", "Fossil")

# One column per source.
g2_wide <- dat |>
  filter(Area %in% regions,
         `Electricity source` %in% c(g2_sources, "Demand", "Total generation")) |>
  select(area = Area, year = Year, source = `Electricity source`,
         twh = `Generation (TWh)`) |>
  pivot_wider(names_from = source, values_from = twh) |>
  mutate(`Net imports` = Demand - `Total generation`)

# The four generation groups should add up to Total generation.
g2_wide |>
  filter(year %in% c(2005, 2015, 2025)) |>
  mutate(gap_generation_TWh = round(`Wind and solar` +
                                    `Hydro, bioenergy and other renewables` +
                                    Nuclear + Fossil - `Total generation`, 2)) |>
  select(area, year, `Total generation`, Demand, `Net imports`,
         gap_generation_TWh)

# One row per area x year x source.
g2_long <- g2_wide |>
  pivot_longer(
    cols = c(`Wind and solar`, `Hydro, bioenergy and other renewables`,
             Nuclear, Fossil, `Net imports`, Demand, `Total generation`),
    names_to = "source",
    values_to = "twh"
  ) |>
  left_join(region_lookup, by = "area")

# Order and label used in Graphs 2 and 2b.
source_lookup <- g2_long |>
  count(source) |>
  filter(source != "Total generation") |>
  mutate(
    source_order = case_match(
      source,
      "Demand" ~ 0,
      "Wind and solar" ~ 1,
      "Hydro, bioenergy and other renewables" ~ 2,
      "Nuclear" ~ 3,
      "Fossil" ~ 4,
      "Net imports" ~ 5
    ),
    source_label = case_match(
      source,
      "Demand" ~ "Demand",
      "Wind and solar" ~ "Wind and solar",
      "Hydro, bioenergy and other renewables" ~ "Hydro, bioenergy & other renewables",
      "Nuclear" ~ "Nuclear",
      "Fossil" ~ "Fossil fuels",
      "Net imports" ~ "Net imports"
    )
  ) |>
  select(source, source_order, source_label)

# Change in each source over two periods of equal length.
g2_changes <- g2_long |>
  filter(source != "Total generation",
         year %in% c(2005, 2015, 2025)) |>
  pivot_wider(names_from = year, values_from = twh) |>
  mutate(
    change_2005_2015 = `2015` - `2005`,
    change_2015_2025 = `2025` - `2015`
  ) |>
  pivot_longer(
    cols = c(change_2005_2015, change_2015_2025),
    names_to = "period",
    values_to = "change_twh"
  ) |>
  mutate(
    period = case_match(
      period,
      "change_2005_2015" ~ "2005-2015",
      "change_2015_2025" ~ "2015-2025"
    ),
    start_twh = case_when(period == "2005-2015" ~ `2005`, .default = `2015`),
    end_twh = case_when(period == "2005-2015" ~ `2015`, .default = `2025`)
  )

# For each region, the demand at the start of each period and change in demand.
g2_demand_change <- g2_changes |>
  filter(source == "Demand") |>
  select(period, area, demand_start = start_twh, demand_change = change_twh)

g2_changes <- g2_changes |>
  left_join(g2_demand_change, by = c("period", "area")) |>
  left_join(source_lookup, by = "source") |>
  mutate(
    # Change as % of demand at the start of the period.
    # Regions on the same scale (+20% = enough to cover 20% of starting demand).
    change_pct = 100 * change_twh / demand_start,
    # Share of the change in demand covered by each source.
    pct_of_demand_change = 100 * change_twh / demand_change
  )

# Confirm that the source changes add up to the demand change.
g2_changes |>
  filter(source != "Demand") |>
  group_by(period, area) |>
  summarise(
    sum_of_pieces_TWh = round(sum(change_twh), 1),
    demand_change_TWh = round(mean(demand_change), 1),
    .groups = "drop"
  )

# Numbers for the report text.
g2_numbers <- g2_changes |>
  arrange(period, area_order, source_order) |>
  mutate(
    start_twh = round(start_twh, 1),
    end_twh = round(end_twh, 1),
    change_twh = round(change_twh, 1),
    change_pct = round(change_pct, 1),
    pct_of_demand_change = round(pct_of_demand_change, 1)
  ) |>
  select(period, area, source, start_twh, end_twh, change_twh,
         change_pct, pct_of_demand_change)

print(g2_numbers)
rio::export(g2_numbers, "tables/g2_change_by_source.csv")

# Graph

# Data for the plot = labels, and the order of regions (World on top) and
# sources (reorder() sorts the categories by the order number).
g2_bars <- g2_changes |>
  filter(source != "Demand") |>
  mutate(
    source_label = reorder(source_label, source_order),
    area_label = reorder(area_label, -area_order)
  )

# Renewable share of generation (%) at the END of each period
# (2015 for 2005-2015, 2025 for 2015-2025) is shown just right of each bar.
g2_renew_end <- g2_long |>
  filter(source %in% c("Wind and solar", "Hydro, bioenergy and other renewables",
                       "Total generation"),
         year %in% c(2015, 2025)) |>
  select(area, area_order, area_label, year, source, twh) |>
  pivot_wider(names_from = source, values_from = twh) |>
  mutate(
    renew_share = 100 * (`Wind and solar` + `Hydro, bioenergy and other renewables`) /
                  `Total generation`,
    period = case_match(year, 2015 ~ "2005-2015", 2025 ~ "2015-2025")
  )

# Where each bar ends on the right (sum of the shares).
g2_bar_end <- g2_bars |>
  group_by(period, area) |>
  summarise(bar_end = sum(change_pct[change_pct > 0]), .groups = "drop")

g2_labels <- g2_renew_end |>
  left_join(g2_bar_end, by = c("period", "area")) |>
  mutate(
    label = paste0(round(renew_share), "%"),
    label_x = bar_end + 2,
    area_label = reorder(area_label, -area_order)
  )

# For the report text, the renewable share at the end of each period.
g2_renew_table <- g2_labels |>
  arrange(period, area_order) |>
  mutate(renew_share = round(renew_share, 1)) |>
  select(period, area, renew_share)

print(g2_renew_table)
rio::export(g2_renew_table, "tables/g2_renewable_share_end_of_period.csv")

# Setting the minimum unit length for text to appear and white text on dark
# colours, dark text on the two light colours.
g2_min_label <- 5
g2_light_sources <- c("Hydro, bioenergy & other renewables", "Net imports")

g2_bars <- g2_bars |>
  mutate(
    plus = case_when(change_pct > 0 ~ "+", .default = ""),
    value_text = paste0(plus, round(change_pct)),
    label_white = case_when(
      abs(change_pct) >= g2_min_label & !(source_label %in% g2_light_sources) ~ value_text,
      .default = ""
    ),
    label_dark = case_when(
      abs(change_pct) >= g2_min_label & source_label %in% g2_light_sources ~ value_text,
      .default = ""
    )
  )

# Renewables green = nuclear purple, fossil brown-grey, imports light grey.
source_cols <- c("Wind and solar"                      = "#009E73",
                 "Hydro, bioenergy & other renewables" = "#74C69D",
                 "Nuclear"                             = "#CC79A7",
                 "Fossil fuels"                        = "#7F6A55",
                 "Net imports"                         = "#C8C8C8")

g2 <- ggplot(g2_bars, aes(x = change_pct, y = area_label)) +
  # Stacked bars: growth to the right of zero, decline to the left.
  geom_col(aes(fill = source_label), width = 0.7,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = label_white, group = source_label),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            colour = "white", size = 2.6, fontface = "bold") +
  geom_text(aes(label = label_dark, group = source_label),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            colour = "grey15", size = 2.6, fontface = "bold") +
  geom_vline(xintercept = 0, colour = "grey30", linewidth = 0.4) +
  facet_wrap(~period) +
  scale_fill_manual(values = source_cols) +
  scale_x_continuous(labels = scales::label_number(suffix = "%", style_positive = "plus"),
                     expand = expansion(mult = c(0.05, 0.15))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title = "Where did the extra electricity come from?",
    subtitle = paste0("Change in electricity generation by source, as % of demand at ",
                      "the start of each period (numbers in the bars).\nBars left of ",
                      "zero = that source generated less at the end of the period ",
                      "than at the start."),
    x = "Change over the period (% of demand at the start of the period)",
    y = NULL,
    caption = paste0("Data: Ember Yearly Electricity Data. Renewables = wind, solar, ",
                     "hydro, bioenergy and other renewables.\nFossil fuels = coal, gas ",
                     "and other fossil. Net imports = imports minus exports. ",
                     "2025 values are partly estimated from monthly data.")
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_text(face = "bold", size = rel(1.25)),
    plot.subtitle = element_text(colour = "grey25", margin = margin(b = 10)),
    plot.caption  = element_text(colour = "grey40", hjust = 0, size = rel(0.8)),
    legend.position      = "top",
    legend.justification = "left",
    legend.title         = element_blank(),
    strip.text           = element_text(face = "bold", hjust = 0, size = rel(1)),
    panel.grid.minor     = element_blank(),
    panel.grid.major.y   = element_blank(),
    panel.spacing.x      = unit(1.5, "lines"),
    plot.margin          = margin(10, 15, 10, 10)
  )

print(g2)

ggsave(g2, filename = "figures/g2_where_extra_electricity_came_from.pdf",
       width = 9, height = 6)


# Graph 2b: Generation by source vs demand, one panel per region
# -------------------------------------------------------------
# Question: A before-and-after comparison can hide when change happened. This
# graph tracks each source's generation against demand year by year in every
# region, to show whether renewables are keeping pace with demand and whether
# fossil generation has levelled off or peaked.
#
# Generation from each source group over time (TWh), with demand as a dashed
# black line.

g2b_data <- g2_long |>
  filter(source %in% c("Demand", g2_sources), year >= 2000) |>
  left_join(source_lookup, by = "source") |>
  mutate(
    series = reorder(source_label, source_order),
    area_label = reorder(area_label, area_order)
  )

g2b_cols <- c("Demand"                              = "#000000",
              "Wind and solar"                      = "#009E73",
              "Hydro, bioenergy & other renewables" = "#74C69D",
              "Nuclear"                             = "#CC79A7",
              "Fossil fuels"                        = "#7F6A55")
g2b_types <- c("Demand" = "22", "Wind and solar" = "solid",
               "Hydro, bioenergy & other renewables" = "solid",
               "Nuclear" = "solid", "Fossil fuels" = "solid")

g2b <- ggplot(g2b_data, aes(x = year, y = twh, colour = series, linetype = series)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~area_label, ncol = 4, scales = "free_y") +
  scale_colour_manual(values = g2b_cols) +
  scale_linetype_manual(values = g2b_types) +
  scale_x_continuous(breaks = c(2000, 2010, 2020)) +
  scale_y_continuous(labels = scales::label_comma(), limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.05))) +
  guides(colour = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1)) +
  labs(
    title = "Is demand growth being met by renewables or by fossil fuels?",
    subtitle = paste0("Electricity generation by source and electricity demand (dashed), ",
                      "TWh, 2000-", max(g2b_data$year),
                      ".\nEach panel has its own vertical scale, so compare the shapes ",
                      "of the lines, not their heights across panels."),
    x = NULL,
    y = "Terawatt-hours (TWh)",
    caption = paste0("Data: Ember Yearly Electricity Data. Fossil fuels = coal, gas ",
                     "and other fossil. Net imports not shown (small).\n",
                     "2025 values are partly estimated from monthly data.")
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_text(face = "bold", size = rel(1.3)),
    plot.subtitle = element_text(colour = "grey25", margin = margin(b = 10)),
    plot.caption  = element_text(colour = "grey40", hjust = 0, size = rel(0.8)),
    legend.position      = "top",
    legend.justification = "left",
    legend.title         = element_blank(),
    legend.key.width     = unit(1.5, "lines"),
    strip.text           = element_text(face = "bold", hjust = 0, size = rel(1.05)),
    panel.grid.minor     = element_blank(),
    panel.spacing        = unit(1, "lines"),
    plot.margin          = margin(10, 15, 10, 10)
  )

print(g2b)

ggsave(g2b, filename = "figures/g2b_generation_by_source_lines.pdf",
       width = 10, height = 6)


# Graph 3: The world vs the typical country
# ----------------------------------------
# Question: Global renewable figures are dominated by a few very large
# electricity systems, especially China, so they may not reflect what happened
# in most countries. Part A shows how much of the world's new renewable
# electricity came from a few big countries; part B compares the world's
# renewable share with the median country's, to test whether the global trend
# matches the typical country's experience.
#
# Two parts: (A) each country's share of all renewable electricity added
# worldwide since 2000; (B) the world's renewable share vs the median country,
# with a band for the middle 50% of countries. The data steps also compute the
# world excluding China, which is kept in the numbers table.

# Data and checks

dat |>
  filter(Year == 2000, `Electricity source` == "Total generation") |>
  count(`Area type`, has_iso3 = !is.na(`ISO 3 code`))

# Renewable share for every area and year for China vs the World.
g3_base <- dat |>
  filter(`Electricity source` %in% c("Renewables", "Total generation"),
         Year >= 2000) |>
  select(area = Area, iso3 = `ISO 3 code`, year = Year,
         source = `Electricity source`, twh = `Generation (TWh)`) |>
  pivot_wider(names_from = source, values_from = twh) |>
  select(area, iso3, year, renew_twh = Renewables, total_twh = `Total generation`) |>
  mutate(renew_share = 100 * renew_twh / total_twh)

dat |>
  filter(Area == "World", `Electricity source` == "Renewables",
         Year %in% c(2000, 2015, 2025)) |>
  select(Year, ember_share = `Share of generation (%)`) |>
  left_join(g3_base |>
              filter(area == "World") |>
              select(Year = year, our_share = renew_share),
            by = "Year")

# (a) World and (c) China.
world <- g3_base |> filter(area == "World")
china <- g3_base |> filter(area == "China")

# (b) World excluding China = subtract China's TWh from the world's TWh.
china_twh <- china |>
  select(year, renew_twh_china = renew_twh, total_twh_china = total_twh)

world_ex_china <- world |>
  select(year, renew_twh, total_twh) |>
  inner_join(china_twh, by = "year") |>
  mutate(renew_share = 100 * (renew_twh - renew_twh_china) /
                             (total_twh - total_twh_china))

# Only countries with data in every year.
years_needed <- max(g3_base$year) - 2000 + 1

complete_countries <- g3_base |>
  filter(!is.na(iso3), !is.na(renew_share), total_twh > 0) |>
  count(area) |>
  filter(n == years_needed)

balanced <- g3_base |>
  inner_join(complete_countries, by = "area")

n_countries_balanced <- nrow(complete_countries)

# Number of countries in the file, and with complete data.
all_countries <- g3_base |>
  filter(!is.na(iso3)) |>
  count(area)
nrow(all_countries)
n_countries_balanced

# Countries dropped from the balanced panel.
all_countries |>
  anti_join(complete_countries, by = "area") |>
  select(area)

typical <- balanced |>
  group_by(year) |>
  summarise(
    median = median(renew_share),
    p25 = quantile(renew_share, 0.25),
    p75 = quantile(renew_share, 0.75)
  )

# Combining the four lines together: one column each, then long format.
g3_wide <- world |>
  select(year, World = renew_share) |>
  left_join(world_ex_china |> select(year, `World excluding China` = renew_share),
            by = "year") |>
  left_join(china |> select(year, China = renew_share), by = "year") |>
  left_join(typical |> select(year, `Median country` = median), by = "year")

g3_lines <- g3_wide |>
  pivot_longer(
    cols = c(World, `World excluding China`, China, `Median country`),
    names_to = "line",
    values_to = "renew_share"
  ) |>
  mutate(
    line_order = case_match(
      line,
      "World" ~ 1,
      "World excluding China" ~ 2,
      "China" ~ 3,
      "Median country" ~ 4
    ),
    line = reorder(line, line_order)
  )

# Numbers for the report text.
g3_numbers <- g3_lines |>
  filter(year %in% c(2000, 2015, max(year))) |>
  mutate(renew_share = round(renew_share, 1)) |>
  select(line, year, renew_share) |>
  pivot_wider(names_from = year, values_from = renew_share)

print(g3_numbers)
rio::export(g3_numbers, "tables/g3_world_vs_typical.csv")

typical |>
  filter(year %in% c(2000, 2015, max(year))) |>
  mutate(median = round(median, 1), p25 = round(p25, 1), p75 = round(p75, 1))

# Graph

# Two parts = (A) each country's share of the world's added renewable
# electricity; (B) world vs median country, combined side by side with patchwork.
library(patchwork)

g3_first <- 2000
g3_last <- max(g3_lines$year)
n_top <- 6

# Part A: who added the world's new renewable electricity?
world_first <- world |> filter(year == g3_first)
world_last <- world |> filter(year == g3_last)
world_added_twh <- world_last$renew_twh - world_first$renew_twh

added_first <- g3_base |>
  filter(!is.na(iso3), year == g3_first) |>
  select(area, twh_first = renew_twh)

added_last <- g3_base |>
  filter(!is.na(iso3), year == g3_last) |>
  select(area, twh_last = renew_twh)

added <- added_first |>
  inner_join(added_last, by = "area") |>
  mutate(added_twh = twh_last - twh_first,
         pct_of_world = 100 * added_twh / world_added_twh) |>
  filter(!is.na(added_twh)) |>
  arrange(desc(added_twh))

added |>
  mutate(added_twh = round(added_twh), pct_of_world = round(pct_of_world, 1)) |>
  select(area, added_twh, pct_of_world) |>
  slice(1:10)

rio::export(added |>
              mutate(added_twh = round(added_twh, 1),
                     pct_of_world = round(pct_of_world, 2)),
            "tables/g3_renewable_added_by_country.csv")

top_countries <- added |>
  slice(1:n_top)
top5_pct <- sum(added$pct_of_world[1:5])

print(paste0("World renewable generation added ", g3_first, "-", g3_last, ": ",
             round(world_added_twh), " TWh"))
print(paste0("Share added by the top 5 countries: ", round(top5_pct, 1), "%"))

# One bar per top country plus "All other countries" (world total minus the
# named countries).
g3_bars <- added |>
  mutate(group = case_when(area %in% top_countries$area ~ area,
                           .default = "All other countries")) |>
  group_by(group) |>
  summarise(added_twh = sum(added_twh), .groups = "drop") |>
  mutate(
    added_twh = case_when(
      group == "All other countries" ~ world_added_twh - sum(top_countries$added_twh),
      .default = added_twh
    ),
    pct_of_world = 100 * added_twh / world_added_twh,
    # Order: biggest at the top, "All other countries" at the bottom.
    bar_order = case_when(group == "All other countries" ~ -1e9,
                          .default = added_twh),
    group = reorder(group, bar_order),
    bar_type = case_when(group == "China" ~ "China",
                         group == "All other countries" ~ "Rest",
                         .default = "Top"),
    label = paste0(round(pct_of_world), "%  (",
                   scales::label_comma()(round(added_twh)), " TWh)")
  )

# Part B: the typical country.
g3_end <- g3_wide |>
  filter(year == g3_last)
typical_gap <- g3_end$`Median country` - g3_end$World

print(paste0("Median country minus world in ", g3_last, ": ",
             round(typical_gap, 1), " percentage points"))

g3_typ <- g3_lines |>
  filter(line %in% c("World", "Median country"))

g3_lab_typ <- g3_typ |>
  filter(year == g3_last) |>
  mutate(label = paste0(line, "  ", round(renew_share), "%"))

band_label <- typical |>
  filter(year == g3_first) |>
  mutate(y = p25 + 1)

typical_text <- case_when(
  abs(typical_gap) < 0.5 ~ paste0("In ", g3_last, ", the median country is level with the world."),
  typical_gap > 0 ~ paste0("In ", g3_last, ", the median country is ", round(typical_gap, 1),
                           " points ABOVE the world."),
  .default = paste0("In ", g3_last, ", the median country is ", round(abs(typical_gap), 1),
                    " points BELOW the world.")
)

g3_title <- paste0(
  "Five countries added ", round(top5_pct), "% of the world's new renewable electricity,\n",
  case_when(
    abs(typical_gap) < 0.5 ~ "and the typical country has kept pace with the world average",
    typical_gap > 0 ~ "but the typical country has moved further than the world average",
    .default = "and the typical country lags behind the world average"
  )
)

# A shared look for both parts.
theme_g3 <- theme_minimal(base_size = 11) +
  theme(
    plot.title.position = "plot",
    plot.title    = element_text(face = "bold", size = rel(1.05)),
    plot.subtitle = element_text(colour = "grey25", margin = margin(b = 8)),
    panel.grid.minor = element_blank(),
    plot.margin = margin(5, 15, 5, 5)
  )

# Part A: bar chart.
g3_part_a <- ggplot(g3_bars, aes(x = pct_of_world, y = group, fill = bar_type)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = label), hjust = -0.08, size = 3.2, colour = "grey15") +
  scale_fill_manual(values = c("China" = "#D55E00",
                               "Top"   = "#009E73",
                               "Rest"  = "grey70"),
                    guide = "none") +
  scale_x_continuous(labels = scales::label_percent(scale = 1),
                     expand = expansion(mult = c(0, 0.55))) +
  labs(
    title = "A. Is the world figure shaped by a few big countries?",
    subtitle = paste0("Share of all renewable electricity added worldwide, ",
                      g3_first, "-", g3_last, ".\nTWh added in brackets."),
    x = "Share of the world's added renewable electricity",
    y = NULL
  ) +
  theme_g3 +
  theme(panel.grid.major.y = element_blank())

# Part B: world vs typical country.
g3_part_b <- ggplot() +
  # Band = middle 50% of countries.
  geom_ribbon(data = typical, aes(x = year, ymin = p25, ymax = p75),
              fill = "#009E73", alpha = 0.12) +
  geom_text(data = band_label, aes(x = year + 0.3, y = y),
            label = "Middle 50% of countries", hjust = 0, vjust = 0,
            size = 3, colour = "#00664A") +
  geom_line(data = g3_typ, aes(x = year, y = renew_share, colour = line),
            linewidth = 1.1) +
  geom_text_repel(data = g3_lab_typ,
                  aes(x = year, y = renew_share, colour = line, label = label),
                  hjust = 0, nudge_x = 0.8, direction = "y", size = 3.3,
                  segment.colour = "grey70", segment.size = 0.3,
                  xlim = c(g3_last + 0.5, NA), seed = 1) +
  scale_colour_manual(values = c("World" = "#000000", "Median country" = "#009E73"),
                      guide = "none") +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2025),
                     expand = expansion(mult = c(0.02, 0.32))) +
  scale_y_continuous(labels = scales::label_percent(scale = 1), limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.05))) +
  coord_cartesian(clip = "off") +
  labs(
    title = "B. Does the typical country follow the world?",
    subtitle = paste0("Renewable share of electricity generation.\n", typical_text),
    x = NULL,
    y = "Renewable share of generation"
  ) +
  theme_g3 +
  theme(panel.grid.major.x = element_blank())

g3 <- g3_part_a + g3_part_b +
  plot_layout(widths = c(1, 1.15)) +
  plot_annotation(
    title = g3_title,
    caption = paste0("Data: Ember Yearly Electricity Data. Renewables = wind, solar, ",
                     "hydro, bioenergy and other renewables.\nA: change in renewable ",
                     "generation (TWh) as a share of the world's change; 'All other ",
                     "countries' = world total minus the named countries.\nB: median ",
                     "country and band use the ", n_countries_balanced, " countries with ",
                     "complete data ", g3_first, "-", g3_last, ". The world figure is ",
                     "weighted by size; the median treats every country equally."),
    theme = theme(
      plot.title   = element_text(face = "bold", size = 15, margin = margin(b = 10)),
      plot.caption = element_text(colour = "grey40", hjust = 0, size = 8.5)
    )
  )

print(g3)

ggsave(g3, filename = "figures/g3_world_vs_typical_country.pdf",
       width = 13, height = 6)


# Graph 4: Map of the change in renewable share, 2000-2025
# -------------------------------------------------------
# Question: Regional averages can hide large differences between countries,
# including some whose renewable share has fallen. This map asks which
# countries raised their renewable share the most between 2000 and 2025, where
# progress has stalled or reversed, and where data is missing. The interactive
# version shows each country's exact numbers on hover.
#
# Colour = change in renewable share of generation (percentage points) between
# g4_start and g4_end, on a red -> yellow -> green spectrum: green = share rose,
# red = share fell, grey = no data. Two outputs: a static vector PDF for the
# report and an interactive HTML map (hover for the exact numbers).

# Data and checks

library(sf)
library(rnaturalearth)
library(plotly)
library(htmlwidgets)

# ggplotly() opens an empty plot window on a Mac. This wrapper gives it an
# invisible device instead and closes it afterwards.
quiet_ggplotly <- function(...) {
  previous <- dev.cur()
  pdf(NULL)
  invisible_dev <- dev.cur()
  on.exit({
    dev.off(invisible_dev)
    if (previous > 1) dev.set(previous)
  })
  ggplotly(...)
}

g4_start <- 2000
g4_end <- 2025

# Change in renewable share for every country.
g4_data <- dat |>
  filter(!is.na(`ISO 3 code`),
         `Electricity source` %in% c("Renewables", "Wind and solar"),
         Year %in% c(g4_start, g4_end)) |>
  select(country = Area, iso3 = `ISO 3 code`, year = Year,
         source = `Electricity source`, share = `Share of generation (%)`) |>
  mutate(var = case_when(
    source == "Renewables" & year == g4_start ~ "renew_start",
    source == "Renewables" & year == g4_end ~ "renew_end",
    source == "Wind and solar" & year == g4_start ~ "ws_start",
    source == "Wind and solar" & year == g4_end ~ "ws_end"
  )) |>
  select(country, iso3, var, share) |>
  pivot_wider(names_from = var, values_from = share) |>
  mutate(change_pp = renew_end - renew_start)

# Renewable TWh in the end year, for the hover box.
g4_twh <- dat |>
  filter(!is.na(`ISO 3 code`), `Electricity source` == "Renewables",
         Year == g4_end) |>
  select(iso3 = `ISO 3 code`, renew_twh_end = `Generation (TWh)`)

g4_data <- g4_data |>
  left_join(g4_twh, by = "iso3")

# How many countries have a change value (FALSE) or miss a year (TRUE)?
g4_data |>
  count(missing_start_or_end = is.na(change_pp))

# Top 10 and bottom 5 countries.
g4_data |>
  arrange(desc(change_pp)) |>
  select(country, renew_start, renew_end, change_pp) |>
  slice(1:10)

g4_data |>
  arrange(change_pp) |>
  select(country, renew_start, renew_end, change_pp) |>
  slice(1:5)

rio::export(g4_data |>
         mutate(renew_start = round(renew_start, 2),
                renew_end = round(renew_end, 2),
                ws_start = round(ws_start, 2),
                ws_end = round(ws_end, 2),
                change_pp = round(change_pp, 2),
                renew_twh_end = round(renew_twh_end, 2)),
       "tables/g4_renewable_change_by_country.csv")

# Text shown when you hover over a country.
g4_data <- g4_data |>
  mutate(
    sign = case_when(change_pp >= 0 ~ "+", .default = ""),
    hover = paste0(
      "<b>", country, "</b><br>",
      "Renewable share ", g4_start, ": ", round(renew_start, 1), "%<br>",
      "Renewable share ", g4_end, ": ", round(renew_end, 1), "%<br>",
      "Change: ", sign, round(change_pp, 1), " pp<br>",
      "Wind & solar share ", g4_end, ": ", round(ws_end, 1), "%<br>",
      "Renewable generation ", g4_end, ": ", round(renew_twh_end, 1), " TWh"
    )
  )

kosovo <- dat |>
  filter(Area == "Kosovo") |>
  slice(1)
kosovo_code <- kosovo$`ISO 3 code`

world_map <- ne_countries(scale = "small", returnclass = "sf") |>
  filter(name != "Antarctica") |>
  mutate(iso3 = case_when(name == "Kosovo" ~ kosovo_code, .default = iso_a3_eh)) |>
  select(map_name = name, iso3)

# Starting with the sf object so that the result is still an sf object.
g4_map <- world_map |>
  left_join(g4_data, by = "iso3")

# Checking the countries which are not on the map.
g4_data |>
  filter(!is.na(change_pp)) |>
  anti_join(st_drop_geometry(world_map), by = "iso3") |>
  select(country)

g4_map |>
  st_drop_geometry() |>
  filter(is.na(change_pp)) |>
  select(map_name)


# Static map (for the PDF report) ---------------------------

# Static map for the PDF report.
lim <- max(abs(g4_map$change_pp), na.rm = TRUE)

g4_colours <- c("#A50026", "#D73027", "#F46D43", "#FDAE61", "#FEE08B", "#FFFFBF",
                "#D9EF8B", "#A6D96A", "#66BD63", "#1A9850", "#006837")
g4_colour_words <- "green = share rose; red = share fell"

g4_cap <- min(40, lim)

# Generating the world map.
g4 <- ggplot(g4_map) +
  geom_sf(aes(fill = change_pp), colour = "white", linewidth = 0.15) +
  scale_fill_gradientn(
    colours = g4_colours,
    limits = c(-g4_cap, g4_cap),
    oob = scales::squish,
    labels = scales::label_number(suffix = " pp", style_positive = "plus"),
    na.value = "grey85",
    name = paste0("Change in renewable share, ", g4_start, "-", g4_end)
  ) +
  coord_sf(crs = "+proj=robin", datum = NA) +
  guides(fill = guide_colourbar(title.position = "top", barwidth = unit(18, "lines"),
                                barheight = unit(0.6, "lines"))) +
  labs(
    title = "Which countries raised their renewable share the most?",
    subtitle = paste0("Change in the renewable share of electricity generation, ",
                      g4_start, " to ", g4_end,
                      ", in percentage points (pp).\n",
                      "Stronger colour = bigger change: ", g4_colour_words,
                      "; grey = no data."),
    caption = paste0("Data: Ember Yearly Electricity Data; map: Natural Earth. ",
                     "Renewables = hydro, bioenergy, other renewables, wind and solar.\n",
                     "Colours are capped at ", round(g4_cap), " pp in either direction (larger ",
                     "changes get the darkest colour). Small countries and islands ",
                     "are too small to see at this scale.\n", g4_end,
                     " values are partly estimated.")
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_text(face = "bold", size = rel(1.25)),
    plot.subtitle = element_text(colour = "grey25", margin = margin(b = 10)),
    plot.caption  = element_text(colour = "grey40", hjust = 0, size = rel(0.8)),
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_text(size = rel(0.85), colour = "grey25"),
    plot.margin  = margin(10, 10, 10, 10)
  )

print(g4)

ggsave(g4, filename = "figures/g4_map_renewable_change.pdf",
       width = 9, height = 5.5)


# Interactive map (hover for the exact numbers) ------------

# Interactive map from the same shapes; hover_text appears in the hover box.
g4_map <- g4_map |>
  mutate(hover_text = case_when(
    is.na(hover) ~ paste0("<b>", map_name, "</b><br>No data"),
    .default = hover
  ))

g4_hover_plot <- ggplot(g4_map) +
  suppressWarnings(
    geom_sf(aes(fill = change_pp, text = hover_text),
            colour = "white", linewidth = 0.15)
  ) +
  scale_fill_gradientn(
    colours = g4_colours,
    limits = c(-g4_cap, g4_cap),
    oob = scales::squish,
    na.value = "grey85",
    name = paste0("Change in<br>renewable share<br>", g4_start, "-", g4_end, " (pp)")
  ) +
  labs(title = paste0("<b>Change in renewable share of electricity, ", g4_start, "-",
                      g4_end, "</b><br><sup>Hover over a country for the exact numbers</sup>")) +
  theme_void(base_size = 11)

g4_interactive <- quiet_ggplotly(g4_hover_plot, tooltip = "text",
                                 width = 1000, height = 560) |>
  style(hoveron = "fills") |>
  layout(hoverlabel = list(align = "left", bgcolor = "white"),
         xaxis = list(showline = FALSE, zeroline = FALSE, showgrid = FALSE,
                      showticklabels = FALSE, title = ""),
         yaxis = list(showline = FALSE, zeroline = FALSE, showgrid = FALSE,
                      showticklabels = FALSE, title = ""),
         title = list(font = list(size = 16), x = 0.02, y = 0.97),
         margin = list(t = 60, b = 40),
         annotations = list(text = "Data: Ember Yearly Electricity Data; map: Natural Earth",
                            x = 0, y = -0.06, xref = "paper", yref = "paper",
                            showarrow = FALSE, xanchor = "left",
                            font = list(size = 10, color = "grey"))) |>
  config(displaylogo = FALSE)

# Saving it as an HTML widget.
saveWidget(g4_interactive, file.path(getwd(), "figures/g4_map_interactive.html"),
           selfcontained = nzchar(Sys.which("pandoc")) ||
                           nzchar(Sys.getenv("RSTUDIO_PANDOC")),
           title = "Change in renewable share of electricity")

g4_interactive


# Clean-up --------------------------------------------------

# Removing the blank Rplots.pdf that R sometimes creates when a plot is drawn
# with no screen open (all graphs are saved in the figures/ folder).
if (file.exists("Rplots.pdf")) invisible(file.remove("Rplots.pdf"))
