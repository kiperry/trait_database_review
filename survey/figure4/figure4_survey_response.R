# Figure 4. Results of insect traits survey. To understand how insect ecologists collect, use, and share insect trait data in their research, we developed a survey that received 233 responses. Most respondents worked with aboveground insect taxa (A). Hymenoptera, Coleoptera, Diptera, Lepidoptera, and Hemiptera were the insect orders most commonly studied by survey respondents (B). When asked about their relationship to trait data, most respondents use insect trait data collected by others or they collect their own trait data (C). When asked about the types of trait data used previously in research, Morphological, environmental preferences, and life history traits were the most common types of trait data respondents used previously in research, but when asked about types of trait data that are of interest for future research, responses increased across all trait categories except morphological (D). Major perceived barriers to working with trait data included time to collect trait data, trait data availability, and standardization of trait data and collection methods (E). To alleviate these barriers for future research, a centralized openly available data repository and standardized protocols for trait data collection were identified by most respondents (F).

# Load Libraries
library(reshape2)
library(ggplot2)
library(tidyverse)
library(dplyr)
library(patchwork)
library(scales)

# Read data
dat <- read.csv("insect_trait_survey_2025.csv")

# Publication Plot Theme
my_theme <- theme(
  panel.background = element_blank(),
  panel.border       = element_rect(fill = NA, linewidth = 0.5),
  panel.grid.major.y = element_blank(),
  panel.grid.minor = element_blank(),
  text = element_text(size = 9, colour = "black"),
  axis.text = element_text(size = 8, colour = "black"),
  axis.title = element_text(size = 9),
  plot.title = element_text(
    size = 10,
    face = "bold",
    hjust = 0
  ),
  plot.tag = element_text(size = 11, face = "bold"),
  plot.margin = margin(6, 10, 6, 6),
  legend.position = "bottom",
  legend.title = element_text(size = 8),
  legend.text = element_text(size = 8),
  legend.key.size = grid::unit(0.35, "cm")
)

# Function to Plot Each Figure Panel
# Horizontal Bar Chart , Sorted by Responses, with Total Count
make_panel <- function(dat, question) {
  
  ggplot(
    dat,
    aes(
      x = Response,
      y = reorder(Category, Response),
      fill = Response
    )
  ) +
    geom_col(width = 0.7) +
    geom_text(
      aes(label = Response),
      hjust = -0.25,
      size = 2.8
    ) +
    scale_fill_gradient(
      low = "#f2cc84",
      high = "#95ccba"
    ) +
    scale_x_continuous(
      breaks = scales::breaks_pretty(n = 4),
      expand = expansion(mult = c(0, 0.18))
    ) +
    labs(
      x = NULL,
      y = NULL,
      title = question
    ) +
    theme_minimal(base_size = 9) +
    my_theme +
    guides(fill = "none")
}

#### Question 1 ----
# What realm is most of your work focused on?
# Select Responses
realm <- melt(dat[,3:5])
colnames(realm) <- c("Category","Response")

# Summarize Total
realm <- realm %>%
  group_by(Category) %>%
  summarise(Response = sum(Response))

# Plot Question Reponses
q1 <- make_panel(realm, "Realm")

#### Question 2 ----
# What insect group(s) do you primarily work on?
taxa <- melt(dat[,7:19])
colnames(taxa) <- c("Category","Response")

taxa <- taxa %>%
  group_by(Category) %>%
  summarise(Response = sum(Response))

q2 <- make_panel(taxa, "Insect Taxon")

#### Question 7 ----
# What is your relationship to insect trait data?
trait_rel <- melt(dat[,41:46])
colnames(trait_rel) <- c("Category","Response")

trait_rel <- trait_rel %>%
  mutate(Category = recode(
    Category,
    "Manage" = "Manage Database",
    "Never_used" = "Never",
    "Collect" = "Collect New Trait Data",
    "Existing_trait_data" = "Use Existing Trait Data"
  )) %>%
  filter(!Category %in% c("Have_used_others", "Commonly_use_others"))

trait_rel <- trait_rel %>%
  group_by(Category) %>%
  summarise(Response = sum(Response)) 

q3 <- make_panel(trait_rel, "Relationship to Trait Data")

#### Question 8 & 9 ----
# If you have used insect trait data in your work, what types of data have you used?
# What types of insect trait data would you be interested to use in future work?

# Question 8
past_trait <- melt(dat[,48:56])
colnames(past_trait) <- c("Category","Response")

past_trait <- past_trait %>%
  mutate(Category = recode(
    Category,
    "used_morphological" = "Morphological",
    "used_physiological" = "Physiological",
    "used_movement" = "Movement",       
    "used_behavioral" = "Behavioral", 
    "used_lifehistory" = "Life History",
    "used_interactions" = "Interactions",  
    "used_trophicposition" = "Trophic Position",
    "used_phenological" = "Phenological",
    "used_envpreferences" = "Environmental Preferences" 
  ))

past_trait <- past_trait %>%
  group_by(Category) %>%
  summarise(Response = sum(Response)) %>%
  mutate(Time = "Past")

# Question 9
future_trait <- melt(dat[,59:67])
colnames(future_trait) <- c("Category","Response")

future_trait <- future_trait %>%
  mutate(Category = recode(
    Category,
    "want_morphological" = "Morphological",
    "want_physiological" = "Physiological",
    "want_movement" = "Movement",       
    "want_behavioral" = "Behavioral", 
    "want_lifehistory" = "Life History",
    "want_interactions" = "Interactions",  
    "want_trophicposition" = "Trophic Position",
    "want_phenological" = "Phenological",
    "want_envpreferences" = "Environmental Preferences" 
  ))

future_trait <- future_trait %>%
  group_by(Category) %>%
  summarise(Response = sum(Response)) %>%
  mutate(Time = "Future")

# Comebine Question 8 and 9
time_trait <- bind_rows(past_trait, future_trait)

trait_order <- time_trait %>%
  group_by(Category) %>%
  summarise(max_response = max(Response, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(max_response) %>%
  pull(Category)

time_trait$Category <- factor(
  time_trait$Category,
  levels = trait_order
)

# Modify Plot to Separate Past and Future
q4 <- ggplot(
  time_trait,
  aes(
    x = Response,
    y = Category,
    fill = Time,
    group = Time
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = Response),
    position = position_dodge(width = 0.8),
    hjust = -0.25,
    size = 2.8
  ) +
  scale_fill_manual(
    values = c(
      "Past" = "#f2cc84",
      "Future" = "#95ccba"
    ),
    breaks = c("Past", "Future"),
    name = "Time Period:"
  ) +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 4),
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    x = NULL,
    y = NULL,
    title = "Past and Future Trait Use"
  ) +
  theme_minimal(base_size = 9) +
  my_theme +
  theme(
    legend.title = element_text(
      face = "bold"
    )
  )

#### Question 10 ----
# What do you perceive as the primary barrier to you using trait data in your future work?
barrier <- melt(dat[,70:82])
colnames(barrier) <- c("Category","Response")

barrier <- barrier %>%
  mutate(Category = recode(
    Category,
    "Time_intensive" = "Time Intensive",
    "Data_availability" = "Availability"
  )) %>%
  filter(Category %in% c("None", "Time Intensive", "Training", "Standardization", "Availability"))

barrier <- barrier %>%
  group_by(Category) %>%
  summarise(Response = sum(Response))

q5 <- make_panel(barrier, "Perceived Barriers") + labs(x = "Number of Responses")

#### Question 14 ----
# If you are willing to share data under certain circumstances, what would reduce barriers for you to share trait data?

share <- melt(dat[,88:91])
colnames(share) <- c("Category","Response")

share <- share %>%
  mutate(Category = recode(
    Category,
    "Standardized_protocol" = "Standardized Protocol",
    "Online_repository" = "Online Repository",
    "Coauthorship" = "Co-authorship",
    "Education_activity" = "Educational Materials"   
  )) 

share <- share %>%
  group_by(Category) %>%
  summarise(Response = sum(Response))


q6 <- make_panel(share, "Barrier Reduction") + labs(x = "Number of Responses")

#### Panel figure ----
figure <- (
  (q1 + q2) /
    (q3 + q4) /
    (q5 + q6)
) +
  plot_annotation(
    tag_levels = "A"
  ) &
  theme(
    plot.tag.position = c(0, 1)
  )

# Save Figure at Journal Resolution
ggsave(
  filename = "figure4.png",
  plot = figure,
  width = 180,
  height = 220,
  units = "mm",
  dpi = 600,
  bg = "white"
)