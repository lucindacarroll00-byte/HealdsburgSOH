
# Healdsburg SOH, Section 1.2: Overall vs. "Real" Vacancy Rate ------------
#
# For the City of Healdsburg (incorporated city, Census place 0633056):
#   B25002  all homes and vacant homes
#   B25004  vacant homes by reason
#
# Overall vacancy rate = all vacant homes / all homes.
# "Real" vacancy rate  = homes actually on the market / all homes. It counts
#   homes for rent, for sale, and rented or sold but not yet moved into, and
#   leaves out second homes (seasonal, recreational or occasional use),
#   homes for migrant workers, and "other" vacant homes.
#
# Chart: one bar for the overall rate, split at the real rate, with a line
# marking where the real rate falls.
#
# To update to the 2021-2025 release, change year_acs5 below to 2025.

# Settings ----------------------------------------------------------------

year_acs5 <- 2024                     # 2024 = ACS 2020-2024 5-year estimates

healdsburg_geoid <- '0633056'         # Healdsburg city, CA
dir_outputs      <- 'outputs/1.2_tenure-and-housing-type'

# loads Sofia Pro (fonts.R in the project folder); charts use the default font without it
path_fonts <- 'fonts.R'


# Packages ----------------------------------------------------------------

library(tidycensus)  # query census api (needs your Census API key)
library(tidyverse)
library(janitor)     # clean column names easily
library(scales)      # labels for ggplot

dir.create(dir_outputs, recursive = TRUE, showWarnings = FALSE)

acs_period <- paste0(year_acs5 - 4, '-', year_acs5)


# Chart Theme (from SOH 2023 set-up) --------------------------------------

font_family <- 'Sofia Pro'
if (file.exists(path_fonts)) source(path_fonts) else font_family <- 'sans'

theme_set(
  theme_bw() +
    theme(
      text = element_text(family = font_family, color = 'gray0', size = 9),
      plot.title = element_text(face = 'bold', hjust = 0.5, size = 11),
      plot.title.position = 'plot',
      plot.caption = element_text(size = 7, color = 'gray40', hjust = 0),
      plot.caption.position = 'plot',
      axis.title = element_text(size = 9, color = 'gray0'),
      axis.title.x = element_text(margin = margin(t = 6)),
      axis.title.y = element_text(margin = margin(r = 6)),
      axis.ticks.x = element_blank(),
      axis.ticks.y = element_line(linewidth = 0.4, color = 'gray70'),
      axis.text = element_text(color = 'gray0', size = 9),
      panel.border = element_blank(),
      panel.grid = element_blank(),
      legend.background = element_blank(),
      legend.position = 'bottom',
      legend.direction = 'horizontal',
      legend.margin = margin(),
      legend.text = element_text(size = 9, margin = margin(0, 10, 0, 5)),
      legend.spacing.x = unit(0, 'cm')
    )
)

colors_tenure <- c('Owner-Occupied' = '#0d3353', 'Renter-Occupied' = '#a1cc3a')

# save a chart as a 6 x 4 in PDF (like SOH 2023) and a PNG for quick review
save_chart <- function(name, width = 6, height = 4) {
  ggsave(file.path(dir_outputs, paste0(name, '.pdf')), width = width, height = height, units = 'in')
  ggsave(file.path(dir_outputs, paste0(name, '.png')), width = width, height = height, units = 'in', dpi = 300)
}


# Query -------------------------------------------------------------------

raw_vacancy <- get_acs(
  geography = 'place',
  variables = c('total_units'         = 'B25002_001',
                'vacant'              = 'B25002_003',
                'for_rent'            = 'B25004_002',
                'rented_not_occupied' = 'B25004_003',
                'for_sale'            = 'B25004_004',
                'sold_not_occupied'   = 'B25004_005'),
  state = 'CA',
  year = year_acs5,
  survey = 'acs5'
)


# Clean -------------------------------------------------------------------

vac <- raw_vacancy %>%
  clean_names(case = 'snake') %>%
  filter(geoid == healdsburg_geoid) %>%
  select(variable, estimate, moe)

get_est <- function(v) vac$estimate[vac$variable == v]
get_moe <- function(v) vac$moe[vac$variable == v]

# homes actually on the market
vars_market <- c('for_rent', 'rented_not_occupied', 'for_sale', 'sold_not_occupied')

total_units <- get_est('total_units')
total_moe   <- get_moe('total_units')
vacant      <- get_est('vacant')
vacant_moe  <- get_moe('vacant')
market      <- sum(vac$estimate[vac$variable %in% vars_market])
market_moe  <- moe_sum(vac$moe[vac$variable %in% vars_market],
                       vac$estimate[vac$variable %in% vars_market])

rate_moes <- c(moe_prop(vacant, total_units, vacant_moe, total_moe),
               moe_prop(market, total_units, market_moe, total_moe))

tidy_rates <- tibble(
  measure    = c('Overall vacancy rate', 'Real vacancy rate'),
  homes      = c(vacant, market),
  homes_moe  = c(vacant_moe, market_moe),
  all_homes  = total_units,
  rate       = homes / all_homes,
  rate_moe   = rate_moes
)

tidy_rates

write_csv(tidy_rates, file.path(dir_outputs, paste0('1.2f_real-vacancy-rate_acs', year_acs5, '.csv')))


# Plot --------------------------------------------------------------------

rate_all    <- vacant / total_units
rate_market <- market / total_units

# one bar, split at the real vacancy rate
bar_parts <- tibble(
  part  = factor(c('On the market', 'Second homes and other'),
                 levels = c('On the market', 'Second homes and other')),
  ymin  = c(0, rate_market),
  ymax  = c(rate_market, rate_all),
  homes = c(market, vacant - market)
)

bar_x  <- 1
bar_hw <- 0.3                                    # half the bar width
line_x <- c(bar_x - bar_hw - 0.06, bar_x + bar_hw + 0.12)

colors_parts <- c('On the market' = '#0d3353', 'Second homes and other' = '#a1cc3a')

ggplot() +
  geom_rect(data = bar_parts,
            aes(xmin = bar_x - bar_hw, xmax = bar_x + bar_hw,
                ymin = ymin, ymax = ymax, fill = part)) +
  # what each part of the bar is
  geom_text(data = bar_parts,
            aes(x = bar_x, y = (ymin + ymax) / 2,
                label = paste0(c('Homes for rent\nor for sale', 'Second homes\nand other vacant'),
                               '\n', comma(homes))),
            color = c('white', 'gray0'),
            size = 8/.pt, lineheight = 0.9, family = font_family) +
  # line marking the real vacancy rate, and one at the overall rate
  annotate('segment', x = line_x[1], xend = line_x[2], y = rate_market, yend = rate_market,
           linewidth = 0.8, color = 'gray0') +
  annotate('segment', x = line_x[1], xend = line_x[2], y = rate_all, yend = rate_all,
           linewidth = 0.8, color = 'gray0') +
  annotate('text', x = line_x[2] + 0.05, y = rate_market, hjust = 0, vjust = 0.5,
           label = paste0('Real vacancy rate: ', percent(rate_market, accuracy = 0.1),
                          '\n(', comma(market), ' homes)'),
           size = 9/.pt, fontface = 'bold', lineheight = 0.9, color = '#0d3353', family = font_family) +
  annotate('text', x = line_x[2] + 0.05, y = rate_all, hjust = 0, vjust = 0.5,
           label = paste0('Overall vacancy rate: ', percent(rate_all, accuracy = 0.1),
                          '\n(', comma(vacant), ' homes)'),
           size = 9/.pt, fontface = 'bold', lineheight = 0.9, color = 'gray0', family = font_family) +
  labs(title = 'Overall vs. Real Vacancy Rate in Healdsburg',
       x = NULL,
       y = 'Share of All Homes',
       caption = str_wrap(paste0(
         'Real vacancy rate counts homes for rent or for sale (including those rented or sold but ',
         'not yet moved into). It leaves out second homes (seasonal, recreational or occasional use) ',
         'and other vacant homes. Both rates are shares of Healdsburg\'s total housing stock. ',
         'Source: U.S. Census Bureau, American Community Survey ', acs_period,
         ' 5-Year Estimates, Tables B25002 and B25004.'), width = 95)) +
  scale_y_continuous(labels = label_percent(accuracy = 1),
                     breaks = breaks_pretty(n = 5),
                     expand = expansion(mult = c(0, 0))) +
  scale_x_continuous(breaks = NULL) +
  scale_fill_manual(values = colors_parts, guide = 'none') +
  coord_cartesian(xlim = c(0.4, 2.6), ylim = c(0, rate_all * 1.15), clip = 'off') +
  theme(axis.ticks.y = element_blank(),
        panel.grid.major.y = element_line(linewidth = 0.4, color = 'gray85'),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.x = element_blank())

save_chart(paste0('1.2f_real-vacancy-rate_acs', year_acs5), width = 5)
