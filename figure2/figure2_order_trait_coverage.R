# Figure 2. Database coverage (%) by insect order (A) and trait category (B) based on the 152 insect trait databases surveyed. Values next to each bar indicate the number of trait databases including that insect order or trait type.

# Load Libraries
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(ggplot2)
library(patchwork)

# Read Data
dat <- read.csv("trait_review_table_s1.csv")

# Function to Calculate Count and % Coverage of Databases Per Category
count_pct <- function(dat, col, label) {
  # rows with a non-empty value in this column (denominator for % of studies)
  n_rows <- sum(!is.na(dat[[col]]) & str_trim(dat[[col]]) != "")
  
  dat %>%
    select(value = all_of(col)) %>%
    separate_rows(value, sep = ",") %>%
    mutate(value = str_to_title(str_trim(value))) %>%
    filter(!is.na(value), value != "") %>%
    count(value, sort = TRUE, name = "count") %>%
    mutate(
      pct_database  = round(100 * count / n_rows, 1),
      variable     = label,
      .before = 1
    )
}

# Calculate Count and % Coverage for Insect Order and Trait Type
insect <- count_pct(dat, "Insect.order", "Insect order")
trait  <- count_pct(dat, "Traits.considered", "Trait")

# Publication Plot Theme
my_theme <- theme(
  panel.background   = element_blank(),
  panel.border       = element_rect(fill = NA, linewidth = 0.5),
  panel.grid.major.y = element_blank(),
  panel.grid.minor   = element_blank(),
  text               = element_text(size = 9),
  axis.text          = element_text(size = 8, colour = "black"),
  axis.title         = element_text(size = 9),
  plot.tag           = element_text(size = 12, face = "bold")
)

# Shared X-Axis Scale Between Figure Panels
xmax        <- max(c(insect$pct_database, trait$pct_database))
fill_limits <- range(c(insect$pct_database, trait$pct_database))

# Function to Plot Each Figure Panel
# Horizontal Bar Chart , Sorted by % Coverage, with Total Count
make_panel <- function(d) {
  ggplot(d, aes(x = pct_database,
                y = reorder(value, pct_database),
                fill = pct_database)) +
    geom_col(width = 0.75) +
    geom_text(aes(label = count), hjust = -0.25, size = 8 / .pt) +
    scale_fill_gradient(low = "#f2cc84", high = "#95ccba",
                        limits = fill_limits) +
    scale_x_continuous(breaks = seq(0, 80, by = 20),
                       expand = expansion(mult = c(0, 0))) +
    coord_cartesian(xlim = c(0, 80), clip = "off") +
    labs(x = "Database Coverage (%)", y = NULL) +
    theme_minimal() +
    my_theme +
    guides(fill = "none")
}

# Plot Each Insect Order and Trait Type Coverage Separately
p_insect <- make_panel(insect) +
  theme(axis.title.x = element_blank()) # Remove X-Axis from Top Panel
p_trait  <- make_panel(trait)

# Create Panel Figure
figure <- (p_insect / p_trait) +
  plot_layout(heights = c(nrow(insect), nrow(trait))) + # Heights Proportional to Row Count Keep Bar Thickness Equal
  plot_annotation(tag_levels = "A")

# Save Figure at Journal Resolution
ggsave("figure2.png", figure, width = 120, height = 160, units = "mm", dpi = 600)

