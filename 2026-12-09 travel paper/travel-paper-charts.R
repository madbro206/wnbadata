# charts for the wnba travel and jet lag paper video (12/9/2026)
#
# paper: Leota et al. (2026), "Home-Court Advantage and the Associations of Travel and Jet Lag with Team
# Performance in the Women's National Basketball Association (WNBA)," Sports Medicine - Open 12:94,
# doi 10.1186/s40798-026-01067-0 (open access). away teams gave up about 0.37 more points for every
# 1,000 miles they traveled in the 7 days before a game.
#
# home margins: her hoop stats, regular season. 2010-2024 match the paper's table 2 within a game or two
# per season (the paper counts a few extra games, probably the commissioner's cup final).
# research gap: Cowley et al. (2021), "Invisible Sportswomen," 5,261 studies in 6 sports science journals.
#
# needs the maps package for the flight map.

library(tidyverse)

LIBERTY <- "#2A9D83"
SPARKS  <- "#6B3FA0"
LIGHT   <- "#D6D2DE"
GRAY    <- "#6F6F6B"
INK     <- "#010101"

theme_wnbadata <- function() {
  theme_minimal(base_size = 15) +
    theme(plot.title.position = "plot", plot.caption.position = "plot",
          plot.title    = element_text(face = "bold", color = INK, size = 19),
          plot.subtitle = element_text(color = GRAY, size = 12.5, margin = margin(b = 14)),
          plot.caption  = element_text(color = GRAY, size = 11, hjust = 0, margin = margin(t = 14)),
          axis.text     = element_text(color = INK, size = 13),
          axis.title    = element_text(color = GRAY, size = 12),
          panel.grid.minor = element_blank(),
          plot.margin   = margin(18, 18, 14, 14))
}

# ---- la to new york ----

PTS_PER_1000 <- 0.37   # extra points an away team gives up per 1,000 miles in the past 7 days (paper, p. 6)

arenas <- tribble(
  ~team,     ~lat,    ~lon,
  "sparks",  34.0430, -118.2673,
  "liberty", 40.6826,  -73.9754
)

# great circle distance and path, which is how the paper measures travel
rad   <- pi / 180
la    <- c(arenas$lat[1], arenas$lon[1]) * rad
ny    <- c(arenas$lat[2], arenas$lon[2]) * rad
angle <- 2 * asin(sqrt(sin((ny[1] - la[1]) / 2)^2 + cos(la[1]) * cos(ny[1]) * sin((ny[2] - la[2]) / 2)^2))
miles <- angle * 3958.8
trip_points <- miles / 1000 * PTS_PER_1000

stopifnot(between(miles, 2400, 2500), round(trip_points, 1) == 0.9)

path <- tibble(f = seq(0, 1, length.out = 100)) |>
  mutate(a = sin((1 - f) * angle) / sin(angle),
         b = sin(f * angle) / sin(angle),
         x = a * cos(la[1]) * cos(la[2]) + b * cos(ny[1]) * cos(ny[2]),
         y = a * cos(la[1]) * sin(la[2]) + b * cos(ny[1]) * sin(ny[2]),
         z = a * sin(la[1]) + b * sin(ny[1]),
         lat = atan2(z, sqrt(x^2 + y^2)) / rad,
         lon = atan2(y, x) / rad)

p_flight <- ggplot() +
  geom_polygon(data = map_data("state"), aes(long, lat, group = group),
               fill = "#ECEAF0", color = "white", linewidth = 0.4) +
  geom_path(data = filter(path, f < 0.97), aes(lon, lat), color = SPARKS, linewidth = 1.4,
            arrow = arrow(length = unit(0.16, "inches"), type = "closed")) +
  geom_point(data = arenas, aes(lon, lat), color = c(SPARKS, LIBERTY), size = 5) +
  annotate("text", x = -118.3, y = 31.2, label = "sparks", fontface = "bold", size = 5.5, color = INK) +
  annotate("text", x = -72.5, y = 38.3, label = "liberty", fontface = "bold", size = 5.5, color = INK) +
  annotate("text", x = -97, y = 45.6, label = paste0(format(round(miles, -1), big.mark = ","), " miles"),
           size = 5.5, color = INK) +
  annotate("text", x = -97, y = 35.6, label = paste0("+", round(trip_points, 1), " points"),
           size = 11, fontface = "bold", color = INK) +
  annotate("text", x = -97, y = 32.6, label = "for the liberty", size = 5.5, color = INK) +
  coord_quickmap(xlim = c(-125, -67), ylim = c(25, 49.5), clip = "off") +
  labs(title = "expected effect of flying from LA to new york",
       subtitle = "0.37 more points allowed per 1,000 miles traveled in the week before a game",
       caption = "chart: @wnbadata\ndata: Leota et al. (2026), Sports Medicine - Open") +
  theme_wnbadata() +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid = element_blank())

# ---- more miles, more points given up ----

# the paper's estimate applied to 0 to 5,000 miles of travel in a week. the busiest 2026 road week
# was about 5,600 miles, so the range stays within real travel
miles_steps <- tibble(miles = seq(0, 5000, 1000)) |>
  mutate(extra = miles / 1000 * PTS_PER_1000)

p_miles <- ggplot(miles_steps, aes(miles, extra)) +
  geom_col(width = 720, fill = SPARKS) +
  geom_text(aes(label = if_else(miles == 0, "0", paste0("+", sprintf("%.1f", extra)))),
            vjust = -0.5, size = 6.5, fontface = "bold", color = INK) +
  scale_x_continuous(breaks = miles_steps$miles, labels = scales::comma) +
  scale_y_continuous(limits = c(0, 2.15), expand = c(0, 0)) +
  labs(title = "extra points away teams give up after traveling",
       subtitle = "by miles traveled in the 7 days before a game",
       caption = "chart: @wnbadata\ndata: Leota et al. (2026), Sports Medicine - Open. 0.37 points per 1,000 miles",
       x = "miles traveled in the week before", y = NULL) +
  theme_wnbadata() +
  theme(panel.grid = element_blank(), axis.text.y = element_blank())

# ---- home margin by season ----

# average points the home team won by, regular season. 2020 was the bubble, so the "home" team was in
# name only. for comparison, 1997-2019 as a whole averaged 3.2 (4,859 games)
seasons <- tribble(
  ~season, ~margin,
  2010,    2.63,
  2011,    3.63,
  2012,    3.37,
  2013,    3.45,
  2014,    2.46,
  2015,    3.42,
  2016,    2.41,
  2017,    3.26,
  2018,    1.53,
  2019,    3.97,
  2020,    0.83,
  2021,    0.45,
  2022,    0.90,
  2023,    1.61,
  2024,    0.79,
  2025,    2.63,
  2026,    1.75
)

p_margin <- ggplot(seasons, aes(season, margin)) +
  geom_line(color = LIBERTY, linewidth = 1) +
  geom_point(color = LIBERTY, size = 5) +
  geom_label(aes(y = margin + 0.3, label = sprintf("%.1f", round(margin + 1e-9, 1))), size = 4.6, color = INK,
             fill = "white", linewidth = 0, label.padding = unit(0.08, "lines")) +
  annotate("text", x = 2020, y = 0.25, label = "bubble", size = 4.3, color = GRAY) +
  scale_x_continuous(breaks = seq(2010, 2026, 4)) +
  scale_y_continuous(limits = c(0, 4.6), breaks = 0:4, expand = expansion(add = c(0.1, 0))) +
  labs(title = "how many points home teams win by",
       subtitle = "average per game, regular season",
       caption = "chart: @wnbadata\ndata: Her Hoop Stats",
       x = NULL, y = NULL) +
  theme_wnbadata() +
  theme(panel.grid.major.x = element_blank())

# ---- who gets studied ----

# Cowley et al. (2021), "Invisible Sportswomen": 5,261 publications in 6 sports science journals, 2014-2020
studies <- tribble(
  ~who,            ~pct,
  "only women",     6,
  "only men",      31,
  "both",          63
)
stopifnot(sum(studies$pct) == 100)

# 100 squares, filled row by row
study_squares <- tibble(i = 1:100) |>
  mutate(col = (i - 1) %% 10, row = (i - 1) %/% 10) |>
  mutate(who = factor(rep(studies$who, studies$pct), levels = studies$who))

p_studies <- ggplot(study_squares, aes(col, -row, fill = who)) +
  geom_tile(width = 0.88, height = 0.88) +
  scale_fill_manual(values = c("only women" = SPARKS, "only men" = LIBERTY, "both" = LIGHT),
                    labels = paste0(studies$who, ": ", studies$pct, "%"), name = NULL) +
  coord_equal() +
  labs(title = "who sports science studies are about",
       subtitle = "out of every 100 studies, 2014 to 2020",
       caption = "chart: @wnbadata\ndata: Cowley et al. (2021), 5,261 studies in 6 journals") +
  theme_wnbadata() +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid = element_blank(),
        legend.position = "bottom", legend.text = element_text(size = 14, color = INK))

# ---- charts (in script order) ----
p_miles    # "they found that away teams who traveled more in the week before a game tended to play worse"
p_flight   # "so if the sparks fly from LA to new york, the liberty would be expected to score about 1 extra point"
p_margin   # "1 point sounds like nothing, but in 2026, home teams only outscored away teams by 1.8"
p_studies  # "31% were only on men, and 6% were only on women"
