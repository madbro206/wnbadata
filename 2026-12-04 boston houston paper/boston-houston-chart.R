# chart for "should the wnba have prioritized boston over houston?" (publish 12/4)
#
# the league blocked the sun's sale to a boston group in 2025, and the team moves to houston for 2027.
# a 2026 paper ranks possible expansion cities by how much profit a new team there would add to the league.
# boston is 1st and houston is 4th, but every city in the top 9 is within $2.5 million.
#
# data: table 1 of Yang et al. (2026), "Application of Multi-Objective MILP Models in WNBA Expansion
# Optimization," Procedia Computer Science 285, 509-517, doi 10.1016/j.procs.2026.07.221 (open access).
# the paper lists these 9 of its 18 candidate cities. the numbers are the model's projections, not
# real wnba finances.

library(tidyverse)

BOSTON  <- "#00843D"
HOUSTON <- "#5B95D6"
LIGHT   <- "#D6D2DE"
GRAY    <- "#8A8A86"
INK     <- "#010101"

# ---- data: table 1, projected increase in annual league profit ($ millions) ----

cities <- tribble(
  ~city,         ~profit,
  "Boston",      24.6,
  "Austin",      24.0,
  "Miami",       23.7,
  "Houston",     23.2,
  "Charlotte",   23.0,
  "Orlando",     22.9,
  "Vancouver",   22.5,
  "Kansas City", 22.3,
  "San Antonio", 22.1
) |>
  mutate(rank = row_number(),
         who  = case_when(city == "Boston" ~ "boston", city == "Houston" ~ "houston", TRUE ~ "other"))

stopifnot(nrow(cities) == 9,
          cities$city[1] == "Boston", cities$rank[cities$city == "Houston"] == 4,
          !is.unsorted(rev(cities$profit)))

boston_lead  <- cities$profit[cities$city == "Boston"] - cities$profit[cities$city == "Houston"]  # 1.4
top9_spread  <- max(cities$profit) - min(cities$profit)                                          # 2.5
boston_share <- boston_lead / cities$profit[cities$city == "Houston"]                            # about 6%

stopifnot(abs(boston_lead - 1.4) < 1e-9, abs(top9_spread - 2.5) < 1e-9)

# ---- chart ----

theme_wnbadata <- function() {
  theme_minimal(base_size = 15) +
    theme(plot.title.position = "plot", plot.caption.position = "plot",
          plot.title    = element_text(face = "bold", color = INK, size = 19),
          plot.subtitle = element_text(color = GRAY, size = 12, margin = margin(b = 14)),
          plot.caption  = element_text(color = GRAY, size = 11, hjust = 0, margin = margin(t = 14)),
          axis.text     = element_text(color = INK, size = 12),
          axis.title    = element_text(color = GRAY, size = 12),
          panel.grid.minor = element_blank(),
          plot.margin   = margin(18, 18, 14, 10))
}
money <- \(x) paste0("$", format(x, nsmall = 1), "M")

# the x axis starts at $0 on purpose, so the bars show how close the cities are
p_cities <- ggplot(cities, aes(x = profit, y = fct_rev(fct_inorder(city)), fill = who)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = money(profit)), hjust = -0.15, color = INK, size = 4.4,
            fontface = ifelse(cities$who == "other", "plain", "bold")) +
  scale_fill_manual(values = c(boston = BOSTON, houston = HOUSTON, other = LIGHT), guide = "none") +
  scale_x_continuous(limits = c(0, 28), breaks = seq(0, 25, 5), labels = \(x) paste0("$", x, "M"),
                     expand = c(0, 0)) +
  labs(title = "projected profit from a new wnba team",
       subtitle = "added league profit per year, top 9 cities in the paper's model",
       caption = "chart: @wnbadata\ndata: Yang et al. (2026), Procedia Computer Science",
       x = NULL, y = NULL) +
  theme_wnbadata() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(size = 13))

# ---- table ----

t_cities <- cities |> select(rank, city, profit)
t_cities

# ---- charts (in script order) ----
p_cities  # "boston would add $24.6 million in profit a year. while houston adds $23.2 million" / "every city in its top 9 is within $2.5 million"
