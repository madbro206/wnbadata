# does sue bird beat the s&p 500? (2026-12-20 video)
#
# card: 2002 Fleer Authentix #101 Sue Bird rookie (/2002), raw and PSA 10
# card sales: every sale on Card Ladder's pages for the raw and PSA 10 versions of the card
#   (25 PSA 10 sales, 78 raw sales, as of 12/19/2026). there are no recorded PSA 10 sales
#   between Jan 2004 and Apr 2019, so that stretch is drawn dashed.
# s&p 500: S&P 500 Total Return index (^SP500TR, dividends reinvested), monthly closes from
#   Yahoo Finance, plus the daily closes on the days each comparison starts and ends.
#
# The data/ folder isn't included in this repo (the sales come from Card Ladder and the index
# closes from Yahoo Finance), so the code is here to read but won't run without it.
#   data/psa10_sales.csv      date,price
#   data/raw_sales.csv        date,price
#   data/sp500tr_monthly.csv  month,close   (month as YYYY-MM)
#
# charts are dark, wide and short (about 1080 x 640) for a vertical video.

library(dplyr)
library(ggplot2)
library(readr)

data_dir <- "~/Desktop/wnbadata/2026-12-20 sue bird vs the s&p 500/data"

# dark mode: black background, white text
BG     <- "#000000"
GRAY   <- "#9A9A96"   # captions, subtitles
INK    <- "#FFFFFF"   # main text

# one color per thing, the same on every chart:
#   PSA 10 = orange, s&p 500 = storm yellow, raw card = storm green
# the green is a brighter take on storm green (#2C5235), which is too dark to read on black
ORANGE       <- "#F57B20"
STORM_YELLOW <- "#FEE11A"
STORM_GREEN  <- "#4FA463"
PSA10_COL <- ORANGE
SP_COL    <- STORM_YELLOW
RAW_COL   <- STORM_GREEN

# sizing: text is set in points, so it stays the same size whatever the window is. on a
# small or narrow plot window the long titles and edge labels used to get cut off. so the
# titles are short, labels sit inside the plot, and clip = "off" lets a label hang past the
# panel edge instead of disappearing. made for about 1080 x 640 (1.7 to 1), still reads at 800 x 560
base_theme <- function() {
  theme_minimal(base_size = 18) +
    theme(
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title    = element_text(face = "bold", color = INK, size = 24),
      plot.subtitle = element_text(color = GRAY, size = 15, margin = margin(b = 10)),
      plot.caption  = element_text(color = GRAY, size = 11, hjust = 0, margin = margin(t = 10)),
      axis.text     = element_text(color = INK, size = 16),
      panel.grid    = element_blank(),
      plot.background  = element_rect(fill = BG, color = NA),
      panel.background = element_rect(fill = BG, color = NA),
      plot.margin   = margin(14, 24, 10, 14)
    )
}

YEAR_BREAKS <- as.Date(paste0(c(2004, 2010, 2015, 2020, 2026), "-01-01"))

psa10 <- read_csv(file.path(data_dir, "psa10_sales.csv"), show_col_types = FALSE)

# the points the script says out loud
callouts <- psa10 |>
  filter(date %in% as.Date(c("2004-01-22", "2019-10-29", "2021-12-27", "2026-10-31"))) |>
  mutate(label = c("$48\n2004", "$42\n2019", "$3,250\nDec 2021", "$1,400\nOct 2026"),
         vjust = c(-0.5, -0.5, -0.35, 1.4),
         hjust = c(0, 0.5, 1.1, 1))

# 1. PSA 10 SALES OVER TIME (script: "then the 2020 card boom hit, and it peaked at $3,250 in december 2021")
gap  <- psa10 |> filter(date <= as.Date("2019-04-24"))
rest <- psa10 |> filter(date >= as.Date("2019-04-24"))

p_psa10 <- ggplot(psa10, aes(date, price)) +
  geom_line(data = gap, color = PSA10_COL, linewidth = 1, linetype = "22", alpha = 0.7) +
  geom_line(data = rest, color = PSA10_COL, linewidth = 1.2) +
  geom_point(color = PSA10_COL, size = 3) +
  geom_point(data = callouts, color = INK, size = 4.5) +
  geom_text(data = callouts, aes(label = label, vjust = vjust, hjust = hjust),
            color = INK, fontface = "bold", size = 6.5, lineheight = 0.9) +
  scale_x_date(breaks = YEAR_BREAKS, date_labels = "%Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(limits = c(0, 3800), labels = scales::dollar, breaks = c(0, 1000, 2000, 3000)) +
  coord_cartesian(clip = "off") +
  labs(title = "every PSA 10 sale of sue bird's rookie card",
       subtitle = "2002 Fleer Authentix #101  \u00b7  no recorded sales from 2004 to 2019",
       caption = "data: Card Ladder  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme()

p_psa10


# 2. RAW SALES OVER TIME (script: "in 2004 her rookie card went for about $30 / now they go for about $215")
# every ungraded sale on Card Ladder's page for the raw card (78 sales, pulled 12/19/2026).
# the 2 labels are medians of the sales in that year: 5 in 2004 ($30), 9 in 2026 ($215.50)
raw <- read_csv(file.path(data_dir, "raw_sales.csv"), show_col_types = FALSE)

raw_callouts <- tibble(
  date  = as.Date(c("2004-10-01", "2021-11-28", "2026-12-17")),
  price = c(30, 525, 400),
  label = c("about $30\n2004", "$525\nNov 2021", "about $215\n2026"),
  vjust = c(-0.6, -0.35, 0),
  hjust = c(0, 1.1, 1)
)

p_raw <- ggplot(raw, aes(date, price)) +
  geom_line(color = RAW_COL, linewidth = 1) +
  geom_point(color = RAW_COL, size = 2.5) +
  geom_text(data = raw_callouts, aes(label = label, vjust = vjust, hjust = hjust),
            color = INK, fontface = "bold", size = 6.5, lineheight = 0.9) +
  scale_x_date(breaks = YEAR_BREAKS, date_labels = "%Y", expand = expansion(mult = c(0.02, 0.03)),
               limits = as.Date(c("2004-01-01", NA))) +
  scale_y_continuous(limits = c(0, 650), labels = scales::dollar, breaks = c(0, 200, 400, 600)) +
  coord_cartesian(clip = "off") +
  labs(title = "every raw sale of sue bird's rookie card",
       subtitle = "2002 Fleer Authentix #101, ungraded",
       caption = "data: Card Ladder  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme()

p_raw


# 3. RAW VS PSA 10 ON ONE SCALE (the contrast: same card, same years)
# the key sits in the empty top-left corner instead of at the line ends, so it never gets cut off
both <- bind_rows(
  raw   |> mutate(grade = "raw"),
  psa10 |> mutate(grade = "PSA 10")
)

p_both <- ggplot(both, aes(date, price, color = grade)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.2) +
  annotate("text", x = as.Date("2004-06-01"), y = c(3100, 2600),
           label = c("PSA 10: $1,400 now", "raw: $215 now"), color = c(PSA10_COL, RAW_COL),
           hjust = 0, fontface = "bold", size = 7) +
  scale_color_manual(values = c("PSA 10" = PSA10_COL, "raw" = RAW_COL), guide = "none") +
  scale_x_date(breaks = YEAR_BREAKS, date_labels = "%Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(limits = c(0, 3500), labels = scales::dollar, breaks = c(0, 1000, 2000, 3000)) +
  coord_cartesian(clip = "off") +
  labs(title = "same sue bird card, graded vs not",
       subtitle = "every sale of the 2002 Fleer Authentix #101 rookie",
       caption = "data: Card Ladder  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme()

p_both


# S&P 500 TOTAL RETURN (dividends reinvested), ^SP500TR on Yahoo Finance, read 12/19/2026.
# monthly closes (each dated to its month's last day) plus the daily closes on the exact
# days the comparisons start and end: Jan 22, 2004 (1,670.73), Aug 20, 2004 (1,620.47, the last
# trading day before the Aug 21 raw sale), Oct 30, 2026 (17,011.14, last trading day before
# the Oct 31 PSA 10 sale), Dec 17, 2026 (16,182.60) and Dec 18, 2026 (16,418.55, latest close)
sp_tr <- read_csv(file.path(data_dir, "sp500tr_monthly.csv"), col_types = "cd") |>
  mutate(date = lubridate::ceiling_date(as.Date(paste0(month, "-01")), "month") - 1) |>
  select(date, close) |>
  bind_rows(tibble(date  = as.Date(c("2004-01-22", "2004-08-20", "2026-10-30", "2026-12-17", "2026-12-18")),
                   close = c(1670.73, 1620.47, 17011.14, 16182.60, 16418.55))) |>
  arrange(date)

# what a starting amount grows to in the s&p between two dates
sp_growth <- function(start_amount, start_date, end_date) {
  sp_tr |>
    filter(date >= as.Date(start_date), date <= as.Date(end_date)) |>
    mutate(value = start_amount * close / first(close))
}


# 4. S&P VS PSA 10 (script: "$48 in 2004 ... $1,400 ... that's 29x")
# $48 put in the s&p on Jan 22, 2004 (the day of the first PSA 10 sale), through Oct 30, 2026
sp_48 <- sp_growth(48, "2004-01-22", "2026-10-30")

p_sp_psa10 <- ggplot() +
  geom_line(data = sp_48, aes(date, value), color = SP_COL, linewidth = 1.3) +
  geom_line(data = psa10, aes(date, price), color = PSA10_COL, linewidth = 1.2) +
  geom_point(data = psa10, aes(date, price), color = PSA10_COL, size = 2.5) +
  annotate("text", x = as.Date("2004-06-01"), y = c(3100, 2600),
           label = c("PSA 10: $48 \u2192 $1,400", "s&p 500: $48 \u2192 $490"), color = c(PSA10_COL, SP_COL),
           hjust = 0, fontface = "bold", size = 7) +
  scale_x_date(breaks = YEAR_BREAKS, date_labels = "%Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(limits = c(0, 3500), labels = scales::dollar, breaks = c(0, 1000, 2000, 3000)) +
  coord_cartesian(clip = "off") +
  labs(title = "$48 in a PSA 10 sue bird vs the s&p 500",
       subtitle = "2004 to 2026  \u00b7  s&p includes reinvested dividends",
       caption = "data: Card Ladder, Yahoo Finance  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme()

p_sp_psa10


# 5. S&P VS RAW (script: "about $30 ... about $215 ... that's only about 7x")
# $30 put in the s&p on Aug 20, 2004 (the first raw sale was Aug 21), through Dec 17, 2026
sp_30 <- sp_growth(30, "2004-08-20", "2026-12-17")

p_sp_raw <- ggplot() +
  geom_line(data = sp_30, aes(date, value), color = SP_COL, linewidth = 1.3) +
  geom_line(data = raw, aes(date, price), color = RAW_COL, linewidth = 1) +
  geom_point(data = raw, aes(date, price), color = RAW_COL, size = 2.2) +
  annotate("text", x = as.Date("2004-06-01"), y = c(540, 460),
           label = c("s&p 500: $30 \u2192 $300", "raw card: $30 \u2192 $215"), color = c(SP_COL, RAW_COL),
           hjust = 0, fontface = "bold", size = 7) +
  scale_x_date(breaks = YEAR_BREAKS, date_labels = "%Y", expand = expansion(mult = c(0.02, 0.03)),
               limits = as.Date(c("2004-01-01", NA))) +
  scale_y_continuous(limits = c(0, 600), labels = scales::dollar, breaks = c(0, 200, 400, 600)) +
  coord_cartesian(clip = "off") +
  labs(title = "$30 in a raw sue bird vs the s&p 500",
       subtitle = "2004 to 2026  \u00b7  s&p includes reinvested dividends",
       caption = "data: Card Ladder, Yahoo Finance  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme()

p_sp_raw


# 6. THE 10X BAR (script: "so to beat the stock market, sue bird has to go up more than 10x")
# raw: median 2004 sale $30 -> median 2026 sale $215.50. s&p: Jan 22, 2004 -> Oct 30, 2026.
# PSA 10: $48 (Jan 22, 2004) -> $1,400 (Oct 31, 2026)
multiples <- tibble(
  what = c("raw sue bird", "s&p 500", "PSA 10 sue bird"),
  x    = c(215.5 / 30, 17011.14 / 1670.73, 1400 / 48)
) |>
  mutate(what = factor(what, levels = rev(what)))

# shows only the bars named in `show`. the other rows stay on the chart empty, so the
# bars don't move when you cut from one stage to the next
multiples_chart <- function(show = multiples$what) {
  d <- multiples |>
    mutate(x_shown = ifelse(what %in% show, x, NA),
           label   = ifelse(what %in% show, paste0(round(x), "x"), ""))
  ggplot(d, aes(x_shown, what)) +
    geom_col(aes(fill = what), width = 0.7, na.rm = TRUE) +
    geom_text(aes(x = ifelse(is.na(x_shown), 0, x_shown), label = label),
              hjust = -0.15, size = 9, fontface = "bold", color = INK) +
    scale_fill_manual(values = c("raw sue bird" = RAW_COL, "s&p 500" = SP_COL, "PSA 10 sue bird" = PSA10_COL), guide = "none") +
    scale_x_continuous(limits = c(0, 34), expand = c(0, 0)) +
    scale_y_discrete(drop = FALSE) +
    labs(title = "how much it grew since 2004",
         caption = "s&p includes reinvested dividends\ndata: Card Ladder, Yahoo Finance  |  chart: @wnbadata", x = NULL, y = NULL) +
    base_theme() +
    theme(axis.text.x = element_blank())
}

# build-up stages, so the 29x isn't shown before the script gets to it
p_multiples_sp  <- multiples_chart("s&p 500")                    # "has to go up more than 10x"
p_multiples_raw <- multiples_chart(c("s&p 500", "raw sue bird")) # "that's only about 7x"
p_multiples     <- multiples_chart()                             # "that's 29x" and the ending

p_multiples


# 7. S&P 500 ALONE (script: "if you put $100 in the s&p 500 back in 2004, today it'd be worth about $1,000")
# $100 on Jan 22, 2004 (same start as the PSA 10 comparison) through Dec 18, 2026 = $983
sp_100 <- sp_growth(100, "2004-01-22", "2026-12-18")

p_sp_100 <- ggplot(sp_100, aes(date, value)) +
  geom_line(color = SP_COL, linewidth = 1.4) +
  annotate("point", x = range(sp_100$date), y = c(100, last(sp_100$value)), color = INK, size = 4.5) +
  annotate("text", x = min(sp_100$date), y = 100, label = "$100\n2004", vjust = -0.4, hjust = 0,
           color = INK, fontface = "bold", size = 6.5, lineheight = 0.9) +
  annotate("text", x = max(sp_100$date), y = last(sp_100$value), label = "today: $983", vjust = -1.6, hjust = 1,
           color = INK, fontface = "bold", size = 6.5, lineheight = 0.9) +
  scale_x_date(breaks = YEAR_BREAKS, date_labels = "%Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(limits = c(0, 1200), labels = scales::dollar, breaks = c(0, 250, 500, 750, 1000)) +
  coord_cartesian(clip = "off") +
  labs(title = "$100 in the s&p 500 in 2004",
       subtitle = "dividends reinvested (s&p 500 total return)",
       caption = "data: S&P 500 Total Return index via Yahoo Finance  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme()

p_sp_100


# 8. WHAT $48 BECAME (script: "$48 in 2004 ... last october one sold for $1,400")
# dollars, not multiples, so it works before the 29x line. s&p: Jan 22, 2004 to Oct 30, 2026
dollars_48 <- tibble(
  what  = c("s&p 500", "PSA 10 sue bird"),
  value = c(48 * 17011.14 / 1670.73, 1400)
) |>
  mutate(what = factor(what, levels = rev(what)))

p_dollars_48 <- ggplot(dollars_48, aes(value, what)) +
  geom_col(aes(fill = what), width = 0.6) +
  geom_text(aes(label = scales::dollar(round(value, -1))), hjust = -0.12, size = 9, fontface = "bold", color = INK) +
  scale_fill_manual(values = c("s&p 500" = SP_COL, "PSA 10 sue bird" = PSA10_COL), guide = "none") +
  scale_x_continuous(limits = c(0, 1750), expand = c(0, 0)) +
  labs(title = "what $48 in 2004 became",
       caption = "s&p includes reinvested dividends\ndata: Card Ladder, Yahoo Finance  |  chart: @wnbadata", x = NULL, y = NULL) +
  base_theme() +
  theme(axis.text.x = element_blank())

p_dollars_48


# chart index (colors on every chart: PSA 10 orange, s&p storm yellow, raw storm green)
#   1. p_psa10  every PSA 10 sale, 2004 to 2026 (the patience / 2020 boom beat)
#   2. p_raw    every raw sale, 2004 to 2026 (the "stock market wins" beat)
#   3. p_both   raw and PSA 10 on one scale (the "only if she's graded" contrast)
#   4. p_sp_psa10  $48 in a PSA 10 vs $48 in the s&p (the "29x" beat)
#   5. p_sp_raw    $30 in a raw card vs $30 in the s&p (the "stock market wins" beat)
#   6. p_multiples raw 7x, s&p 10x, PSA 10 29x. build-up stages: p_multiples_sp (s&p only),
#      p_multiples_raw (s&p + raw), then p_multiples (all 3)
#   7. p_sp_100    $100 in the s&p in 2004 -> $983 (the opener, s&p alone)
#   8. p_dollars_48  $48 became $490 in the s&p vs $1,400 as a PSA 10 (dollars, before the 29x)
#
# order for the edit:
#   "$100 in the s&p 500 back in 2004"      p_sp_100
#   "has to go up more than 10x"             p_multiples_sp
#   "$30 ... $215 ... only about 7x"         p_multiples_raw
#   "so the stock market wins"               p_sp_raw
#   "$48 in 2004 ... $1,400"                 p_dollars_48
#   "that's 29x"                             p_multiples
#   "almost 3 to 1" / "only if patient"      p_sp_psa10
#   "peaked at $3,250 in december 2021"      p_psa10
#   "does sue bird beat the s&p 500?"        p_multiples


# run any line below to draw that chart (in script order)
p_sp_100
p_multiples_sp
p_multiples_raw
p_sp_raw
p_dollars_48
p_multiples
p_sp_psa10
p_psa10
p_raw
p_both
