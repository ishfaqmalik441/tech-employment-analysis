# Install if needed:
install.packages(c("tidyverse","patchwork","ggtext","scales","viridis","RColorBrewer"))

# Load packages
library(tidyverse)
library(patchwork)
library(ggtext)
library(scales)
library(viridis)
library(RColorBrewer)

# Read the data
df <- read_csv("tech_employment_2000_2025.csv")

# Crisis shading helper — reuse across plots
crisis_bands <- list(
  annotate("rect", xmin=2000.5, xmax=2002.5, ymin=-Inf, ymax=Inf,
           fill="#e74c3c", alpha=0.10),
  annotate("rect", xmin=2008, xmax=2010, ymin=-Inf, ymax=Inf,
           fill="#e67e22", alpha=0.10),
  annotate("rect", xmin=2019.5, xmax=2021.8, ymin=-Inf, ymax=Inf,
           fill="#8e44ad", alpha=0.10),
  annotate("rect", xmin=2022, xmax=2024, ymin=-Inf, ymax=Inf,
           fill="#2980b9", alpha=0.10)
)

# Shared color palettes
CRISIS_CLR    <- "#e63946"
RECOVERY_CLR  <- "#2d6a4f"
HIRE_CLR      <- "#457b9d"
LAYOFF_CLR    <- "#e63946"
BG            <- "white"
GRID_CLR      <- "#eeeeee"
TEXT_CLR      <- "#1a1a2e"
SUBTEXT_CLR   <- "#555577"

# Common clean theme
theme_tech <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.title      = element_text(face = "bold", size = 14),
      plot.subtitle   = element_text(color = "grey50", size = 11),
      axis.title      = element_text(size = 11),
      legend.position = "top",
      legend.title    = element_text(size = 10),
      panel.grid.minor = element_blank(),
      plot.margin     = margin(12, 16, 12, 12)
    )
}

# Exclude Amazon to avoid warehouse-worker scale distortion
agg_all <- df %>%
  group_by(year) %>%
  summarise(
    total_hires   = sum(new_hires,  na.rm = TRUE) / 1000,
    total_layoffs = sum(layoffs,    na.rm = TRUE) / 1000
  ) %>%
  pivot_longer(c(total_hires, total_layoffs),
               names_to = "metric", values_to = "headcount_k") %>%
  mutate(metric = recode(metric,
                         total_hires   = "New Hires",
                         total_layoffs = "Layoffs"))

# Minimum value of the log-scaled y-axis
y_min <- min(agg_all$headcount_k) * 0.8

# Crisis label positions (x, y)
crisis_labels <- tribble(
  ~x,    ~y,   ~label,
  2001.5, 220,  "Dot-Com\nBubble Burst",
  2008.7, 220,  "2008\nFinancial Crisis",
  2020, 230,  "COVID-19",
  2022.7, 70,  "Tech\nWinter"
)

# The Line Plot
p1 <- ggplot(agg_all, aes(x = year, y = headcount_k, color = metric)) +
  annotate("rect", xmin=2000, xmax=2003, ymin=y_min, ymax=Inf,
           fill="#e74c3c", alpha=0.09) +
  annotate("rect", xmin=2007.5, xmax=2010, ymin=y_min, ymax=Inf,
           fill="#e67e22", alpha=0.09) +
  annotate("rect", xmin=2019, xmax=2021, ymin=y_min, ymax=Inf,
           fill="#8e44ad", alpha=0.09) +
  annotate("rect", xmin=2021.5, xmax=2024, ymin=y_min, ymax=Inf,
           fill="#2980b9", alpha=0.09) +
  geom_text(data = crisis_labels, aes(x=x, y=y, label=label),
            inherit.aes = FALSE, size = 3, color = "grey45",
            fontface = "italic", lineheight = 0.85) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_y_log10(
    breaks = c(10, 20, 50, 100, 200, 500, 1000),
    labels = c("10k", "20k", "50k", "100k", "200k", "500k", "1M"),
    name   = "Headcount (log scale)"
  ) +
  scale_color_manual(values = c("New Hires" = "#27ae60", "Layoffs" = "#e74c3c")) +
  scale_x_continuous(breaks = seq(2001, 2025, 2)) +
  # scale_y_continuous(labels = label_comma(suffix = "k")) +
  labs(
    title    = "Tech Hiring Booms & Layoff Spikes Align with Economic Crises (2001–2025)",
    subtitle = "25 US tech companies",
    x = "Year", y = "Total Headcount (thousands)", color = NULL
  ) +
  theme_tech()
p1

# The Heatmap Plot
heat_df <- df %>%
  mutate(net_pct = net_change / replace(employees_start, employees_start == 0, NA) * 100) %>%
  group_by(company) %>%
  mutate(total_net = sum(net_change, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(company = fct_reorder(company, total_net))

p2 <- ggplot(heat_df, aes(x = year, y = company, fill = net_pct)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_vline(xintercept = c(2000.5, 2003.5, 2007.5, 2010.5,
                            2019.5, 2021.5, 2024.5),
             linetype = "dotted", color = CRISIS_CLR, alpha = 0.8, linewidth = 0.7) +
  annotate("segment", x = 2000.5, xend = 2003.5, y = 25.5, yend = 25.5,
           colour = CRISIS_CLR, linewidth = 0.8) +
  annotate("text", x = 2002, y = 26, label = "Dot-Com Bust",
           colour = CRISIS_CLR, size = 2.5, fontface = "bold") +
  annotate("segment", x = 2007.5, xend = 2010.5, y = 25.5, yend = 25.5,
           colour = CRISIS_CLR, linewidth = 0.8) +
  annotate("text", x = 2009, y = 26, label = "Fin. Crisis",
           colour = CRISIS_CLR, size = 2.5, fontface = "bold") +
  annotate("segment", x = 2019.5, xend = 2021.5, y = 25.5, yend = 25.5,
           colour = CRISIS_CLR, linewidth = 0.8) +
  annotate("text", x = 2020.5, y = 26, label = "COVID-19",
           colour = CRISIS_CLR, size = 2.5, fontface = "bold") +
  annotate("segment", x = 2021.5, xend = 2024.5, y = 25.5, yend = 25.5,
           colour = CRISIS_CLR, linewidth = 0.8) +
  annotate("text", x = 2023, y = 26, label = "Tech Winter",
           colour = CRISIS_CLR, size = 2.5, fontface = "bold") +
  scale_fill_gradient2(
    low      = "#c0392b",
    mid      = "#f9f9f9",
    high     = "#27ae60",
    midpoint = 0,
    limits   = c(-40, 40),
    oob      = squish,
    name     = "Net Workforce Change %",
    labels   = label_percent(scale = 1),
    guide = guide_colorbar(barheight = 1,
                           title.position = "top", title.hjust = 0.5)
  ) +
  scale_x_continuous(breaks = seq(2001, 2025, 2)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 1.5))) + 
  labs(
    title    = "Workforce Expansion vs Contraction by Company and Year",
    subtitle = "Green = net hiring growth | Red = net workforce reduction | Crisis years marked",
    x = "Year", y = NULL
  ) +
  theme_tech() +
  theme(axis.text.y = element_text(size = 9),
        legend.key.width = unit(1.5, "cm"))
p2

# ---------------------------------------------------------------------------
# The following plots were created but not used in the presentation due to 
# time constraints

# Ranked Bar plot to show layoffs done in each crisis by the top 10 
# companies who did the most cumulative layoffs across the 25 years.

# Without log scale & Amazon
crisis_eras <- df %>%
  filter(company != "Amazon", year %in% c(2001, 2002, 2003, 2008, 2009, 2010, 2022, 2023)) %>%
  mutate(era = case_when(
    year %in% c(2001, 2002, 2003) ~ "Dot-Com Burst\n(2001–03)",
    year %in% c(2008, 2009, 2010) ~ "2008 Fin. Crisis\n(2008–10)",
    year %in% c(2022, 2023) ~ "Tech Winter\n(2022–23)"
  )) %>%
  group_by(company, era) %>%
  summarise(total_layoffs = sum(layoffs, na.rm = TRUE) / 1000, .groups = "drop")

# Top 10 companies by cumulative crisis layoffs
top10 <- crisis_eras %>%
  group_by(company) %>%
  summarise(s = sum(total_layoffs)) %>%
  slice_max(s, n = 10) %>%
  pull(company)

p3 <- crisis_eras %>%
  filter(company %in% top10) %>%
  ggplot(aes(x = fct_reorder(company, total_layoffs, sum),
             y = total_layoffs, fill = era)) +
  geom_col(position = "dodge", width = 0.75) +
  scale_fill_manual(values = c(
    "Dot-Com Burst\n(2001–03)"  = "#e74c3c",
    "2008 Fin. Crisis\n(2008–10)" = "#e67e22",
    "Tech Winter\n(2022–23)"    = "#2980b9"
  )) +
  coord_flip() +
  scale_y_continuous(labels = label_comma(suffix = "k")) +
  labs(
    title    = "Which Companies Cut the Most Jobs During Each Tech Crisis?",
    subtitle = "Total layoffs per crisis era | Top 8 companies by cumulative cuts",
    x = NULL, y = "Total Layoffs (thousands)", fill = "Crisis Era"
  ) +
  theme_tech()
p3

# With log scale and Amazon
crisis_eras_noamz <- df %>%
  filter(
    year %in% c(2001, 2002, 2003, 2008, 2009, 2010, 2022, 2023, 2024)
  ) %>%
  mutate(era = case_when(
    year %in% c(2001, 2002, 2003) ~ "Dot-Com Burst (2001–03)",
    year %in% c(2008, 2009, 2010) ~ "2008 Fin. Crisis (2008–10)",
    year %in% c(2022, 2023, 2024) ~ "Tech Winter (2022–24)"
  )) %>%
  group_by(company, era) %>%
  summarise(total_layoffs = sum(layoffs, na.rm = TRUE), .groups = "drop") %>%
  filter(total_layoffs > 0)   # log(0) is undefined — remove zero-layoff rows

top10_noamz <- crisis_eras_noamz %>%
  group_by(company) %>%
  summarise(s = sum(total_layoffs)) %>%
  slice_max(s, n = 10) %>%
  pull(company)

p3_log <- crisis_eras_noamz %>%
  filter(company %in% top10_noamz) %>%
  ggplot(aes(
    x    = total_layoffs,
    y    = fct_reorder(company, total_layoffs, sum),  # sort by total
    fill = era
  )) +
  geom_col(position = "dodge", width = 0.75) +
  scale_x_log10(
    breaks = c(100, 500, 1000, 5000, 10000, 50000, 150000),
    labels = c("100", "500", "1k", "5k", "10k", "50k", "150k"),
    name   = "Total Layoffs (log scale)"
  ) +
  annotation_logticks(sides = "b", alpha = 0.3) +
  scale_fill_manual(values = c(
    "Dot-Com Burst (2001–03)"    = "#e74c3c",
    "2008 Fin. Crisis (2008–10)" = "#e67e22",
    "Tech Winter (2022–24)"      = "#2980b9"
  )) +
  labs(
    title    = "Crisis Layoffs by Company — Log Scale",
    subtitle = "Top 10 companies | Log x-axis makes small-company cuts visible alongside large ones",
    x = "Total Layoffs (log)", y = NULL, fill = "Crisis Era"
  ) +
  theme_tech() +
  theme(legend.position = "top")
p3_log


# Ranked Bar plot to show hiring done in each recovery period by the top 10 
# companies who did the most cumulative hiring across the 25 years.
recovery_eras <- df %>%
  mutate(era = case_when(
    year %in% 2004:2006 ~ "Post Dot-Com (04–06)",
    year %in% 2011:2013 ~ "Post 2008 Crisis (11–13)",
    year == 2021        ~ "Post-COVID Boom (2021)",
    year %in% 2024:2025 ~ "Post Tech Winter (24–25)",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(era)) %>%
  filter(company != "Amazon") %>%
  group_by(company, era) %>%
  summarise(hires_k = sum(new_hires, na.rm = TRUE) / 1000, .groups = "drop")

top10_recovery <- recovery_eras %>%
  group_by(company) %>%
  summarise(s = sum(hires_k)) %>%
  slice_max(s, n = 10) %>%
  pull(company)

p4 <- recovery_eras %>%
  filter(company %in% top10_recovery) %>%
  ggplot(aes(y = fct_reorder(company, hires_k, sum),
             x = hires_k, fill = era)) +
  geom_col() +
  scale_fill_brewer(palette = "Set2") +
  scale_x_continuous(labels = label_comma(suffix = "k")) +
  labs(
    title    = "Who Hired Most Aggressively in Tech Recovery Periods?",
    subtitle = "Cumulative new hires in 2–3 years after each major crisis",
    x = "Total New Hires (thousands)", y = NULL, fill = "Recovery Period"
  ) +
  theme_tech()

p4

# Line plot to show the comparison of changes in 
# US. unemployment rate and GDP growth with the Avg. Hiring Rate across
# all companies for the past 25 years.
macro <- df %>%
  group_by(year) %>%
  summarise(
    avg_hire_rate = mean(hiring_rate_pct, na.rm = TRUE),
    unemployment  = first(unemployment_rate_us_pct),
    gdp           = first(gdp_growth_us_pct)
  ) %>%
  pivot_longer(c(avg_hire_rate, unemployment, gdp),
               names_to = "metric", values_to = "value") %>%
  mutate(metric = recode(metric,
                         avg_hire_rate = "Avg Tech Hiring Rate %",
                         unemployment  = "US Unemployment Rate %",
                         gdp           = "US GDP Growth %"))

p5 <- ggplot(macro, aes(x = year, y = value, color = metric)) +
  crisis_bands +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey70") +
  geom_line(aes(linetype = metric), linewidth = 1.1) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "Avg Tech Hiring Rate %" = "#27ae60",
    "US Unemployment Rate %"  = "#e74c3c",
    "US GDP Growth %"         = "#2980b9"
  )) +
  scale_linetype_manual(values = c("solid","dashed","dotted")) +
  scale_x_continuous(breaks = seq(2001, 2025, 2)) +
  labs(
    title    = "Tech Hiring Rate Inversely Tracks Unemployment Across Crises",
    subtitle = "Avg industry hiring rate (%) vs US macro indicators | Crisis bands shaded",
    x = "Year", y = "Rate / Growth (%)", color = NULL, linetype = NULL
  ) +
  theme_tech() +
  guides(color = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1))

p5


# Paneled ranked bar plot to show the top 8 companies who cut the most
# people in each crisis and the top 8 companies who hired the most people 
# in each recovery period.
base_theme <- theme_minimal(base_size = 11) +
  theme(
    plot.background    = element_rect(fill = BG, colour = NA),
    panel.background   = element_rect(fill = BG, colour = NA),
    panel.grid.major   = element_line(colour = GRID_CLR, linewidth = 0.4),
    panel.grid.minor   = element_blank(),
    axis.text          = element_text(colour = SUBTEXT_CLR, size = 8),
    axis.title         = element_text(colour = TEXT_CLR, size = 9, face = "bold"),
    plot.title         = element_text(colour = TEXT_CLR, size = 13, face = "bold",
                                      margin = margin(b = 4)),
    plot.subtitle      = element_text(colour = SUBTEXT_CLR, size = 9,
                                      margin = margin(b = 10)),
    plot.caption       = element_text(colour = SUBTEXT_CLR, size = 7,
                                      hjust = 0, margin = margin(t = 8)),
    legend.position    = "bottom",
    legend.text        = element_text(colour = SUBTEXT_CLR, size = 8),
    legend.title       = element_text(colour = TEXT_CLR, size = 8, face = "bold"),
    strip.text         = element_text(colour = TEXT_CLR, size = 9, face = "bold"),
    plot.margin        = margin(14, 14, 10, 14)
  )

crises_def <- list(
  list(label = "Dot-Com Bust\n(2001–2003)",      years = 2001:2003),
  list(label = "Financial Crisis\n(2008–2010)",   years = 2008:2010),
  list(label = "Post-COVID\nCorrection (2022–24)",years = 2022:2024)
)
recovery_def <- list(
  list(label = "Recovery I\n(2004–2007)",    years = 2004:2007),
  list(label = "COVID Boom\n(2020–2021)",    years = 2020:2021),
  list(label = "Recovery II\n(2011–2019)",   years = 2011:2019)
)

crisis_totals <- bind_rows(lapply(crises_def, function(cd) {
  df %>%
    filter(year %in% cd$years) %>%
    group_by(company) %>%
    summarise(total_layoffs = sum(layoffs, na.rm = TRUE), .groups = "drop") %>%
    mutate(period = cd$label)
}))

recovery_totals <- bind_rows(lapply(recovery_def, function(rd) {
  df %>%
    filter(year %in% rd$years) %>%
    group_by(company) %>%
    summarise(total_hires = sum(new_hires, na.rm = TRUE), .groups = "drop") %>%
    mutate(period = rd$label)
}))

# Top 8 per period
top_layoffs <- crisis_totals %>%
  filter(company != "Amazon") %>%
  group_by(period) %>%
  slice_max(total_layoffs, n = 8) %>%
  ungroup()

top_hires <- recovery_totals %>%
  filter(company != "Amazon") %>%
  group_by(period) %>%
  slice_max(total_hires, n = 8) %>%
  ungroup()

# Order companies within each period
top_layoffs <- top_layoffs %>%
  mutate(company_period = paste(company, period),
         period = factor(period, levels = c("Dot-Com Bust\n(2001–2003)",
                                            "Financial Crisis\n(2008–2010)",
                                            "Post-COVID\nCorrection (2022–24)")))

top_hires <- top_hires %>%
  mutate(period = factor(period, levels = c("Recovery I\n(2004–2007)",
                                            "COVID Boom\n(2020–2021)",
                                            "Recovery II\n(2011–2019)")))
top_layoffs <- top_layoffs %>%
  group_by(period) %>%
  mutate(company_f = paste0(company, "___", as.integer(period)),
         company_f = factor(company_f, levels = company_f[order(total_layoffs)])) %>%
  ungroup()

top_hires <- top_hires %>%
  group_by(period) %>%
  mutate(company_f = paste0(company, "___", as.integer(period)),
         company_f = factor(company_f, levels = company_f[order(total_hires)])) %>%
  ungroup()

# Helper to strip the suffix from axis labels
strip_suffix <- function(x) sub("___.*$", "", x)

p6a <- ggplot(top_layoffs, aes(x=company_f, y=total_layoffs, fill=total_layoffs)) +
  geom_col(show.legend=FALSE, width=0.7) +
  geom_text(aes(label=comma(total_layoffs, scale=1/1000, suffix="K")),
            hjust=-0.15, size=2.5, colour=TEXT_CLR) +
  coord_flip() +
  facet_wrap(~period, scales="free", nrow=1) +
  scale_x_discrete(labels=strip_suffix) + 
  scale_y_continuous(labels=label_comma(scale=1/1000, suffix="K"),
                     expand=expansion(mult=c(0, 0.25))) +
  scale_fill_gradient(low="#fcc5c0", high=CRISIS_CLR) +
  labs(title="Companies with Highest Layoffs During Each Crisis",
       subtitle="Total headcount reductions across each crisis window",
       x=NULL, y="Total Layoffs") +
  base_theme +
  theme(strip.background=element_rect(fill="#fff0f0", colour=NA),
        strip.text=element_text(size=8))

p6b <- ggplot(top_hires, aes(x=company_f, y=total_hires, fill=total_hires)) +
  geom_col(show.legend=FALSE, width=0.7) +
  geom_text(aes(label=comma(total_hires, scale=1/1000, suffix="K")),
            hjust=-0.15, size=2.5, colour=TEXT_CLR) +
  coord_flip() +
  facet_wrap(~period, scales="free", nrow=1) +
  scale_x_discrete(labels=strip_suffix) + 
  scale_y_continuous(labels=label_comma(scale=1/1000, suffix="K"),
                     expand=expansion(mult=c(0, 0.25))) +
  scale_fill_gradient(low="#b7e4c7", high="#1b7a4e") +
  labs(title="Companies with Highest Hiring During Each Recovery",
       subtitle="Total new hires across each recovery / boom window",
       x=NULL, y="Total New Hires") +
  base_theme +
  theme(strip.background=element_rect(fill="#f0fff5", colour=NA),
        strip.text=element_text(size=8))

p6_final <- p6a / p6b +
  plot_annotation(
    title="Crisis Cuts vs. Recovery Hires (Company-Level)",
    subtitle="Which companies contracted most during downturns - and which drove the recoveries?",
    caption="Source: Tech Employment Dataset",
    theme=theme(
      plot.title=element_text(size=14, face="bold", colour=TEXT_CLR),
      plot.subtitle=element_text(size=9, colour=SUBTEXT_CLR),
      plot.caption=element_text(size=7, colour=SUBTEXT_CLR),
      plot.background=element_rect(fill=BG, colour=NA)
    ))
p6_final
