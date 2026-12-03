# charts for "ncaa three point line 5 years later" (publish 12/3)
# sequel to the 10/31/24 and 1/9/23 three point line videos
#
# the women's ncaa three point line moved from 20 ft 9 in to 22 ft 1.75 in before the 2021-22 season
# (and from 19 ft 9 in to 20 ft 9 in before 2011-12)
#
# d1 numbers: her hoop stats, D1 vs D1 regular season games only, as of 12/2/2026.
#   wehoop agrees within about 0.1 every season. 2026-27 is a partial season (through 12/2)
# caitlin clark: official iowa season totals (all games)

library(tidyverse)

BLUE  <- "#5B95D6"
GRAY  <- "#8A8A86"
LIGHT <- "#D6D2DE"
INK   <- "#010101"
CAPTION_TWIN <- "D1 teams: D1 vs D1 regular season games. Clark: official season totals\nData: Her Hoop Stats | @wnbadata"
CAPTION <- "D1 vs D1 regular season games\nData: Her Hoop Stats | @wnbadata"

season_label <- \(end_year) paste0(end_year - 1, "-", substr(end_year, 3, 4))
short_season <- \(end_year) paste0(substr(end_year - 1, 3, 4), "-", substr(end_year, 3, 4))   # "20-21"

# ---- data ----

d1 <- tribble(
  ~end_year, ~fg3m,  ~fg3a,  ~fg3_rate, ~games, ~fg2_pct, ~pts_per_3a, ~pts_per_2a,
  2010,      55215, 173173, 28.38,     5308,    42.67,    0.957,       0.853,
  2011,      55393, 174741, 28.78,     5258,    42.59,    0.951,       0.852,
  2012,      51191, 166713, 27.38,     5267,    42.00,    0.921,       0.840,
  2013,      52790, 172764, 27.96,     5325,    42.00,    0.917,       0.840,
  2014,      58462, 185195, 28.87,     5393,    43.99,    0.947,       0.880,
  2015,      56538, 179850, 28.63,     5355,    43.11,    0.943,       0.862,
  2016,      59157, 189004, 29.96,     5350,    43.37,    0.939,       0.867,
  2017,      62191, 196200, 31.12,     5351,    43.73,    0.951,       0.875,
  2018,      63924, 200329, 31.78,     5350,    44.30,    0.957,       0.886,
  2019,      64881, 205413, 32.46,     5383,    44.30,    0.948,       0.886,
  2020,      61421, 196074, 32.00,     5177,    43.98,    0.940,       0.880,
  2021,      45030, 143139, 32.90,     3677,    44.71,    0.944,       0.894,   # covid season, fewer games
  2022,      60845, 197007, 32.28,     5210,    44.50,    0.927,       0.890,   # first season at the new line
  2023,      65188, 209305, 32.58,     5514,    44.95,    0.934,       0.899,
  2024,      66153, 212544, 32.67,     5558,    45.19,    0.934,       0.904,
  2025,      68429, 218679, 33.62,     5589,    45.66,    0.939,       0.913,
  2026,      68991, 223468, 33.93,     5624,    45.47,    0.926,       0.909,
  2027,      16432,  54278, 34.84,     1327,    45.97,    0.908,       0.919    # partial, through 12/2
) |>
  mutate(fg3_pct = 100 * fg3m / fg3a,
         fg3a_pg = fg3a / (2 * games),          # games = D1 vs D1 games, 2 teams each
         season  = season_label(end_year),
         partial = end_year == 2027)

clark <- tribble(
  ~end_year, ~class,       ~games, ~fg3m, ~fg3a,
  2021,      "freshman",   30,     116,   286,
  2022,      "sophomore",  32,      91,   274,
  2023,      "junior",     38,     140,   360,
  2024,      "senior",     39,     201,   532
) |>
  mutate(fg3_pct = 100 * fg3m / fg3a,
         fg3a_pg = fg3a / games,
         season  = season_label(end_year))

# the numbers the script says out loud
stopifnot(
  round(d1$fg3_pct[d1$end_year == 2021], 1) == 31.5,   # "before the change, d1 teams shot 31.5%"
  round(d1$fg3_pct[d1$end_year == 2026], 1) == 30.9,   # "in 2025-26 d1 teams were 30.9%"
  round(d1$fg3a_pg[d1$end_year == 2022], 1) == 18.9,   # "in the first season with the new line, 18.9 threes a game"
  round(d1$pts_per_3a[d1$end_year == 2026], 2) == 0.93,
  round(d1$pts_per_2a[d1$end_year == 2026], 2) == 0.91,
  round(clark$fg3_pct, 1) == c(40.6, 33.2, 38.9, 37.8)
)

# ---- charts ----

theme_wnbadata <- function() {
  theme_minimal(base_size = 15) +
    theme(plot.title.position = "plot", plot.caption.position = "plot",
          plot.title    = element_text(face = "bold", colour = INK, size = 19),
          plot.subtitle = element_text(colour = GRAY, size = 12, margin = margin(b = 14)),
          plot.caption  = element_text(colour = GRAY, size = 10, hjust = 0, margin = margin(t = 14)),
          axis.text     = element_text(colour = INK, size = 11),
          axis.title    = element_text(colour = GRAY, size = 12),
          strip.text    = element_text(face = "bold", colour = INK, size = 14, hjust = 0),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.margin   = margin(18, 18, 14, 10))
}
pct <- \(x) paste0(x, "%")

MOVE <- 2021.5   # between 2020-21 and 2021-22
move_marker <- list(
  geom_vline(xintercept = MOVE, linetype = "dashed", colour = GRAY, linewidth = 0.5),
  annotate("text", x = MOVE + 0.08, y = Inf, label = "line moved back", hjust = 0, vjust = 1.6,
           colour = GRAY, size = 3.6)
)

# 1. the hook: clark's 3P% next to the d1 3P%, same y axis
# both panels share the y axis on purpose: clark's drop (7.4 points) vs the d1 drop (0.6) at the same scale
twin <- bind_rows(
  clark |> transmute(panel = "Caitlin Clark, Iowa", end_year, fg3_pct, class),
  d1 |> filter(end_year >= 2019, !partial) |>
    transmute(panel = "All D1 women's teams", end_year, fg3_pct, class = NA_character_)
) |>
  mutate(panel = factor(panel, c("Caitlin Clark, Iowa", "All D1 women's teams")),
         below = panel == "Caitlin Clark, Iowa" & end_year == 2022)   # label under the low point

p_twin <- ggplot(twin, aes(end_year, fg3_pct)) +
  move_marker +
  geom_line(colour = BLUE, linewidth = 1.1) +
  geom_point(colour = BLUE, size = 3) +
  geom_text(aes(label = sprintf("%.1f%%", fg3_pct), vjust = if_else(below, 2, -1.1)), size = 3.7, colour = INK) +
  geom_text(data = \(d) filter(d, !is.na(class)), aes(y = 25.8, label = class),
            size = 3.3, colour = GRAY) +
  facet_wrap(~panel, scales = "free_x") +
  scale_x_continuous(breaks = 2019:2026, labels = short_season, expand = expansion(add = 0.4)) +
  scale_y_continuous(limits = c(25, 44), breaks = seq(25, 40, 5), labels = pct) +
  labs(title = "3-point percentage by season",
       subtitle = "the NCAA moved the women's 3-point line back 16.75 inches before 2021-22",
       x = NULL, y = NULL, caption = CAPTION_TWIN) +
  theme_wnbadata() +
  theme(axis.text.x = element_text(size = 9.5, lineheight = 0.9),
        panel.spacing = unit(1.6, "lines"))

# 2. the same two panels as separate charts. same y axis (25% to 44%) on both, so cutting between them
# keeps the comparison honest
twin_y <- scale_y_continuous(limits = c(25, 44), breaks = seq(25, 40, 5), labels = pct)

p_clark <- twin |>
  filter(panel == "Caitlin Clark, Iowa") |>
  ggplot(aes(end_year, fg3_pct)) +
  move_marker +
  geom_line(colour = BLUE, linewidth = 1.1) +
  geom_point(colour = BLUE, size = 3.2) +
  geom_text(aes(label = sprintf("%.1f%%", fg3_pct), vjust = if_else(below, 2, -1.1)), size = 4.2, colour = INK) +
  geom_text(aes(y = 25.8, label = class), size = 3.8, colour = GRAY) +
  scale_x_continuous(breaks = 2021:2024, labels = season_label, expand = expansion(add = 0.4)) +
  twin_y +
  labs(title = "Caitlin Clark's 3-point percentage at Iowa",
       x = NULL, y = NULL, caption = "Official season totals\nData: Her Hoop Stats | @wnbadata") +
  theme_wnbadata()

p_d1_twin <- twin |>
  filter(panel == "All D1 women's teams") |>
  ggplot(aes(end_year, fg3_pct)) +
  move_marker +
  geom_line(colour = BLUE, linewidth = 1.1) +
  geom_point(colour = BLUE, size = 3.2) +
  geom_text(aes(label = sprintf("%.1f%%", fg3_pct)), vjust = -1.1, size = 4, colour = INK) +
  scale_x_continuous(breaks = 2019:2026, labels = season_label, expand = expansion(add = 0.4)) +
  twin_y +
  labs(title = "D1 women's 3-point percentage",
       subtitle = "the NCAA moved the women's 3-point line back 16.75 inches before 2021-22",
       x = NULL, y = NULL, caption = CAPTION) +
  theme_wnbadata() +
  theme(axis.text.x = element_text(size = 10))

# 3. for "teams are still less accurate from three than they were when the line was closer":
# p_d1_twin's 25-44% axis (shared with clark) makes the d1 drop invisible, so this one zooms in and adds the
# average at each line. old line = 2013-14 through 2020-21 (from the third season after the 2011 move, when
# the 2011 dip had recovered). new line = 2021-22 through 2025-26. both pooled (all makes / all attempts)
eras <- d1 |>
  filter(!partial, end_year >= 2014) |>
  mutate(era = if_else(end_year <= 2021, "old line", "new line")) |>
  group_by(era) |>
  summarise(start = min(end_year), end = max(end_year), avg = 100 * sum(fg3m) / sum(fg3a), .groups = "drop")

stopifnot(round(eras$avg[eras$era == "old line"], 1) == 31.5, round(eras$avg[eras$era == "new line"], 1) == 31.1)

p_d1_zoom <- d1 |>
  filter(!partial, end_year >= 2014) |>
  ggplot(aes(end_year, fg3_pct)) +
  move_marker +
  geom_segment(data = eras, aes(x = start - 0.3, xend = end + 0.3, y = avg, yend = avg),
               inherit.aes = FALSE, colour = INK, linewidth = 0.9) +
  geom_line(colour = BLUE, linewidth = 1, alpha = 0.6) +
  geom_point(colour = BLUE, size = 3) +
  # labels under each average line, on a white box so the season line can't run through them
  geom_label(data = eras, aes(x = (start + end) / 2, y = avg - 0.11, label = sprintf("%s average: %.1f%%", era, avg)),
             inherit.aes = FALSE, size = 4, colour = INK, fontface = "bold", fill = "white",
             label.size = 0, label.padding = unit(0.15, "lines")) +
  scale_x_continuous(breaks = 2014:2026, labels = short_season) +
  scale_y_continuous(limits = c(30.4, 32.3), breaks = seq(30.5, 32, 0.5), labels = pct) +
  labs(title = "D1 women's 3-point percentage",
       subtitle = "(y axis zoomed in)",
       x = NULL, y = NULL, caption = CAPTION) +
  theme_wnbadata() +
  theme(axis.text.x = element_text(size = 10))

# 4. for "the typical player who took 100+ threes both years only dropped 0.7 percentage points ... so the new
# line probably explains about 1 percentage point of caitlin clark's drop, not the full 7":
# clark's real seasons plus a hollow dot where she'd have landed in 2021-22 with the typical drop.
# typical drop = a same-player check in wehoop (D1 vs D1 regular season): 174 players took 100+ threes in both
# seasons, and the median change was -0.7 points
SAME_PLAYER_MEDIAN <- -0.7
clark_2021 <- round(clark$fg3_pct[clark$end_year == 2021], 1)    # 40.6
expected_2022 <- clark_2021 + SAME_PLAYER_MEDIAN                  # 39.9
stopifnot(round(expected_2022, 1) == 39.9)

p_clark_expected <- twin |>
  filter(panel == "Caitlin Clark, Iowa") |>
  ggplot(aes(end_year, fg3_pct)) +
  move_marker +
  annotate("segment", x = 2021, xend = 2022, y = clark_2021, yend = expected_2022,
           colour = GRAY, linetype = "dashed", linewidth = 0.8) +
  annotate("point", x = 2022, y = expected_2022, shape = 21, size = 3.6, colour = GRAY, fill = "white", stroke = 1.3) +
  annotate("text", x = 2022, y = expected_2022, vjust = -1.1, size = 4, colour = GRAY,
           label = sprintf("%.1f%% with a typical drop", expected_2022)) +
  geom_line(colour = BLUE, linewidth = 1.1) +
  geom_point(colour = BLUE, size = 3.2) +
  geom_text(aes(label = sprintf("%.1f%%", fg3_pct), vjust = if_else(below, 2, -1.1)), size = 4.2, colour = INK) +
  geom_text(aes(y = 25.8, label = class), size = 3.8, colour = GRAY) +
  scale_x_continuous(breaks = 2021:2024, labels = season_label, expand = expansion(add = 0.4)) +
  twin_y +
  labs(title = "Caitlin Clark's 3-point percentage at Iowa",
       subtitle = "hollow dot: her freshman year minus the typical drop when the line moved (0.7 points)",
       x = NULL, y = NULL,
       caption = "Clark: official season totals. Typical drop: median of 174 D1 players with 100+ threes in both seasons\nData: Her Hoop Stats, wehoop | @wnbadata") +
  theme_wnbadata()

# 5. d1 3P% over every season in her hoop stats, both line moves marked
p_d1_pct <- d1 |>
  filter(!partial) |>
  ggplot(aes(end_year, fg3_pct)) +
  move_marker +
  geom_vline(xintercept = 2011.5, linetype = "dotted", colour = LIGHT, linewidth = 0.6) +
  annotate("text", x = 2011.58, y = Inf, label = "moved back\n1 ft", hjust = 0, vjust = 1.3,
           colour = GRAY, size = 3.3, lineheight = 0.9) +
  geom_line(colour = BLUE, linewidth = 1.1) +
  geom_point(colour = BLUE, size = 2.6) +
  geom_text(data = \(d) filter(d, end_year %in% c(2021, 2026)),
            aes(label = sprintf("%.1f%%", fg3_pct)), vjust = -1.2, size = 3.8, colour = INK, fontface = "bold") +
  scale_x_continuous(breaks = seq(2010, 2026, 2), labels = season_label) +
  scale_y_continuous(limits = c(29.5, 33), labels = pct) +
  labs(title = "D1 women's 3-point percentage",
       subtitle = "D1 vs D1 regular season games",
       x = NULL, y = NULL, caption = CAPTION) +
  theme_wnbadata()

# 6. threes per team per game, with this season so far as a hollow point
p_3pa <- d1 |>
  filter(end_year >= 2016) |>
  ggplot(aes(end_year, fg3a_pg)) +
  move_marker +
  geom_line(data = \(d) filter(d, !partial), colour = BLUE, linewidth = 1.1) +
  geom_point(aes(shape = partial), colour = BLUE, size = 3, stroke = 1.2, fill = "white") +
  # this season's point has no number on purpose: the season average keeps changing as more games are played
  geom_text(data = \(d) filter(d, end_year %in% c(2021, 2022, 2026)),
            aes(label = sprintf("%.1f", fg3a_pg)), vjust = -1.2, size = 3.8, colour = INK) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
  scale_x_continuous(breaks = 2016:2027, labels = \(x) if_else(x == 2027, "2026-27\nso far", season_label(x))) +
  scale_y_continuous(limits = c(17, 21.5)) +
  labs(title = "3-pointers attempted per team per game",
       subtitle = "D1 women, D1 vs D1 regular season games",
       x = NULL, y = NULL, caption = CAPTION) +
  theme_wnbadata() +
  theme(axis.text.x = element_text(size = 9.5, lineheight = 0.9))

# 7. points per shot: threes vs twos (free throws not counted)
pps <- d1 |>
  filter(!partial, end_year >= 2016) |>
  select(end_year, `3-pointers` = pts_per_3a, `2-pointers` = pts_per_2a) |>
  pivot_longer(-end_year, names_to = "shot", values_to = "pps")

p_pps <- ggplot(pps, aes(end_year, pps, colour = shot)) +
  move_marker +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  geom_text(data = \(d) filter(d, end_year == 2026),
            aes(label = sprintf("%s  %.2f", shot, pps)), hjust = -0.12, size = 3.8, colour = INK, show.legend = FALSE) +
  scale_colour_manual(values = c(`3-pointers` = BLUE, `2-pointers` = GRAY), guide = "none") +
  scale_x_continuous(breaks = 2016:2026, labels = season_label, expand = expansion(add = c(0.4, 2.2))) +
  scale_y_continuous(limits = c(0.85, 0.97)) +
  labs(title = "Points per shot, D1 women",
       subtitle = "made shots x point value / attempts, free throws not counted",
       x = NULL, y = NULL, caption = CAPTION) +
  theme_wnbadata() +
  theme(axis.text.x = element_text(size = 9.5))

# ---- tables ----

t_clark <- clark |> transmute(season, class, games, fg3m, fg3a, fg3_pct = round(fg3_pct, 1), fg3a_pg = round(fg3a_pg, 1))

# ---- charts (in script order) ----
p_clark   # "caitlin clark's three point percentage went down from 40.6% as a freshman ... to just 33.2%"
p_twin    # same, next to all D1 teams
p_d1_zoom # "teams are still less accurate from three than they were when the line was closer"
p_d1_twin # "before the change, 31.5% ... in 2025-26, 30.9%"
p_d1_pct  # same beat, every season back to 2009-10 (includes the 2011 move)
p_clark_expected # "the typical player who took 100+ threes both years only dropped 0.7 percentage points"

as.data.frame(t_clark)
p_3pa     # "in the first season with the new line, teams took 18.9 threes a game ... so far this season"
p_pps     # "last season a three was worth 0.93 points a shot ... and a two was worth 0.91"

