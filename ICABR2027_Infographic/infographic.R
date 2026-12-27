
# ============================================================
# ICABR CONFERENCE SUBMISSIONS INFOGRAPHIC
# LinkedIn Edition | Portrait 4:5
# ============================================================


# 1. LOAD LIBRARIES
# ============================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(patchwork)
library(sf)
library(rnaturalearth)
library(countrycode)
library(scales)
library(stringr)


# 2. READ DATA
# ============================================================

input_file <- "C:/Users/diego/Desktop/data.xlsx"

df <- read_excel(input_file)

df_selected <- df %>%
  select(
    sa_organisation,
    sa_country,
    acceptance
  )


# 3. DEFINE ICABR COLOUR PALETTE
# ============================================================

icabr_green  <- "#60743A"
icabr_orange <- "#D9632E"
icabr_copper <- "#B76A45"
icabr_gold   <- "#D49A55"
icabr_sage   <- "#C9D5B0"
icabr_bg     <- "#F7F7F2"
icabr_text   <- "#333333"
icabr_grey   <- "#E3E5DE"

icabr_palette <- c(
  icabr_green,
  icabr_orange,
  icabr_copper,
  icabr_gold,
  icabr_sage
)


# 4. CLEAN AND STANDARDIZE DATA
# ============================================================

df_selected <- df_selected %>%
  
  mutate(
    
    sa_organisation = na_if(
      str_squish(as.character(sa_organisation)),
      ""
    ),
    
    sa_country = na_if(
      str_squish(as.character(sa_country)),
      ""
    ),
    
    acceptance = coalesce(
      na_if(
        str_squish(as.character(acceptance)),
        ""
      ),
      "Missing"
    ),
    
    acceptance = str_to_title(acceptance),
    
    # Create simplified institutional names for matching
    
    organisation_key = sa_organisation %>%
      str_to_lower() %>%
      str_replace_all("[^a-z0-9]+", " ") %>%
      str_squish(),
    
    # Standardize variations of UC Berkeley
    
    sa_organisation = case_when(
      
      organisation_key %in% c(
        "berkeley",
        "berkely",
        "uc berkeley",
        "uc berkely",
        "u c berkeley",
        "university of berkeley",
        "university of berkely",
        "university of california berkeley",
        "university of california berkely",
        "university of california at berkeley",
        "university of california at berkely"
      ) ~ "University of California, Berkeley",
      
      TRUE ~ sa_organisation
    ),
    
    # Convert country names to ISO3 codes
    
    country_iso3 = countrycode(
      sa_country,
      origin = "country.name",
      destination = "iso3c"
    )
  )


# 5. CALCULATE SUMMARY STATISTICS
# ============================================================

total_submissions <- nrow(df_selected)

total_countries <- n_distinct(
  df_selected$country_iso3,
  na.rm = TRUE
)

total_institutions <- n_distinct(
  df_selected$sa_organisation,
  na.rm = TRUE
)


# 6. CREATE A CONSISTENT ICABR THEME
# ============================================================

icabr_theme <- theme_void(base_size = 12) +
  
  theme(
    
    plot.title = element_text(
      face = "bold",
      size = 17,
      colour = icabr_orange,
      hjust = 0.5,
      margin = margin(b = 12)
    ),
    
    plot.background = element_rect(
      fill = icabr_bg,
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = icabr_bg,
      colour = NA
    ),
    
    plot.margin = margin(8, 12, 8, 12),
    
    text = element_text(
      colour = icabr_text,
      family = "sans"
    )
  )


# 7. PREPARE COUNTRY DATA
# ============================================================

country_counts <- df_selected %>%
  
  filter(!is.na(country_iso3)) %>%
  
  count(
    country_iso3,
    name = "submissions"
  )


# 8. GET WORLD BOUNDARIES
# ============================================================

world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
) %>%
  
  # Remove Antarctica
  
  filter(adm0_a3 != "ATA")


world_data <- world %>%
  
  left_join(
    country_counts,
    by = c("adm0_a3" = "country_iso3")
  )


# 9. CREATE WORLD MAP
# ============================================================

map_plot <- ggplot(world_data) +
  
  geom_sf(
    aes(fill = submissions),
    colour = "white",
    linewidth = 0.15
  ) +
  
  scale_fill_gradient(
    low = icabr_sage,
    high = icabr_green,
    na.value = icabr_grey,
    name = "Submissions",
    breaks = breaks_pretty(n = 4)
  ) +
  
  coord_sf(
    xlim = c(-180, 180),
    ylim = c(-60, 85),
    expand = FALSE,
    datum = NA
  ) +
  
  labs(
    title = "Geographical Distribution of Submissions"
  ) +
  
  icabr_theme +
  
  theme(
    
    legend.position = "bottom",
    
    legend.title = element_text(
      size = 10,
      face = "bold"
    ),
    
    legend.text = element_text(
      size = 10
    ),
    
    legend.background = element_rect(
      fill = icabr_bg,
      colour = NA
    )
  ) +
  
  guides(
    
    fill = guide_colourbar(
      barwidth = grid::unit(6, "cm"),
      barheight = grid::unit(0.35, "cm"),
      title.position = "left",
      title.vjust = 0.5
    )
  )


# 10. PREPARE SUBMISSION TYPE DATA
# ============================================================

acceptance_counts <- df_selected %>%
  
  count(
    acceptance,
    name = "submissions",
    sort = TRUE
  ) %>%
  
  mutate(
    
    acceptance = factor(
      acceptance,
      levels = acceptance
    )
  )


# Assign colours to submission categories

submission_colours <- setNames(
  
  rep(
    icabr_palette,
    length.out = nrow(acceptance_counts)
  ),
  
  as.character(acceptance_counts$acceptance)
)


# Assign consistent colours to known submission types

known_colours <- c(
  "Paper" = icabr_green,
  "Panel Session" = icabr_orange,
  "Case Study" = icabr_copper,
  "Missing" = icabr_grey
)


matched_categories <- intersect(
  names(submission_colours),
  names(known_colours)
)


submission_colours[matched_categories] <-
  known_colours[matched_categories]


# 11. CREATE DOUGHNUT CHART
# ============================================================

pie_plot <- ggplot(
  
  acceptance_counts,
  
  aes(
    x = 2,
    y = submissions,
    fill = acceptance
  )
  
) +
  
  geom_col(
    width = 1,
    colour = icabr_bg,
    linewidth = 0.8
  ) +
  
  scale_x_continuous(
    limits = c(0.5, 2.5),
    expand = c(0, 0)
  ) +
  
  coord_polar(
    theta = "y"
  ) +
  
  scale_fill_manual(
    values = submission_colours,
    name = NULL
  ) +
  
  labs(
    title = "Submission Type"
  ) +
  
  icabr_theme +
  
  theme(
    
    legend.position = "right",
    
    legend.direction = "vertical",
    
    legend.text = element_text(
      size = 12,
      colour = icabr_text
    ),
    
    legend.key.size = grid::unit(
      0.55,
      "cm"
    ),
    
    legend.spacing.y = grid::unit(
      0.2,
      "cm"
    ),
    
    legend.background = element_rect(
      fill = icabr_bg,
      colour = NA
    ),
    
    legend.key = element_rect(
      fill = icabr_bg,
      colour = NA
    )
  ) +
  
  guides(
    
    fill = guide_legend(
      ncol = 1,
      byrow = TRUE
    )
  )


# 12. PREPARE TOP 7 INSTITUTIONS
# ============================================================

top_organisations <- df_selected %>%
  
  filter(!is.na(sa_organisation)) %>%
  
  count(
    sa_organisation,
    name = "submissions"
  ) %>%
  
  arrange(
    desc(submissions),
    sa_organisation
  ) %>%
  
  slice_head(n = 7) %>%
  
  mutate(
    
    # Highlight highest-ranked institution(s)
    
    leading = submissions == max(submissions),
    
    # Reverse order for horizontal ranking
    
    sa_organisation = factor(
      sa_organisation,
      levels = rev(sa_organisation)
    )
  )


# 13. CREATE TOP 7 INSTITUTIONS BAR CHART
# ============================================================

bar_plot <- ggplot(
  
  top_organisations,
  
  aes(
    x = submissions,
    y = sa_organisation,
    fill = leading
  )
  
) +
  
  geom_col(
    width = 0.65
  ) +
  
  scale_fill_manual(
    
    values = c(
      "FALSE" = icabr_green,
      "TRUE" = icabr_orange
    ),
    
    guide = "none"
  ) +
  
  scale_x_continuous(
    
    breaks = NULL,
    
    expand = expansion(
      mult = c(0, 0.05)
    )
  ) +
  
  scale_y_discrete(
    
    labels = function(x) {
      str_wrap(x, width = 42)
    },
    
    expand = expansion(
      add = 0.6
    )
  ) +
  
  labs(
    title = "Top 7 Submitting Institutions",
    x = NULL,
    y = NULL
  ) +
  
  icabr_theme +
  
  theme(
    
    axis.text.y = element_text(
      size = 12,
      colour = icabr_text,
      lineheight = 0.95,
      hjust = 1,
      margin = margin(r = 8)
    ),
    
    axis.text.x = element_blank(),
    
    axis.ticks = element_blank(),
    
    axis.title = element_blank(),
    
    axis.line = element_blank(),
    
    panel.grid = element_blank(),
    
    plot.margin = margin(
      10, 15, 10, 12
    )
  )


# 14. CREATE SUMMARY STATISTICS PANEL
# ============================================================

summary_data <- data.frame(
  
  position = c(1, 2),
  
  value = c(
    total_countries,
    total_institutions
  ),
  
  label = c(
    "Countries Represented",
    "Unique Institutions"
  )
)


summary_plot <- ggplot(
  
  summary_data,
  
  aes(x = position)
  
) +
  
  geom_text(
    
    aes(
      y = 0.65,
      label = comma(value)
    ),
    
    size = 10,
    fontface = "bold",
    colour = icabr_green
  ) +
  
  geom_text(
    
    aes(
      y = 0.20,
      label = label
    ),
    
    size = 3.6,
    colour = icabr_text
  ) +
  
  scale_x_continuous(
    limits = c(0.5, 2.5)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1)
  ) +
  
  icabr_theme


# 15. COMBINE INFOGRAPHIC
# ============================================================

infographic <- (
  
  wrap_elements(full = summary_plot) /
    
    wrap_elements(full = map_plot) /
    
    wrap_elements(full = pie_plot) /
    
    wrap_elements(full = bar_plot)
  
) +
  
  plot_layout(
    
    heights = c(
      0.9,  # Summary statistics
      3.8,  # World map
      2.3,  # Doughnut chart
      3.5   # Institutional ranking
    )
  )


# 16. ADD MAIN TITLE
# ============================================================

infographic <- infographic +
  
  plot_annotation(
    
    title = "ICABR 2027 Conference: The Rundown",
    
    subtitle = paste(
      "Geographical Distribution, Submission Types",
      "and Institutional Representation"
    ),
    
    theme = theme(
      
      plot.title = element_text(
        face = "bold",
        size = 25,
        colour = icabr_orange,
        hjust = 0.5,
        margin = margin(b = 8)
      ),
      
      plot.subtitle = element_text(
        size = 11,
        colour = icabr_text,
        hjust = 0.5,
        margin = margin(b = 12)
      ),
      
      plot.background = element_rect(
        fill = icabr_bg,
        colour = NA
      ),
      
      plot.margin = margin(
        15, 15, 15, 15
      )
    )
  )


# 17. DISPLAY INFOGRAPHIC
# ============================================================

print(infographic)


# 18. EXPORT LINKEDIN INFOGRAPHIC
# ============================================================

ggsave(
  
  filename = file.path(
    dirname(input_file),
    "ICABR_LinkedIn_Infographic.png"
  ),
  
  plot = infographic,
  
  width = 9,
  
  height = 11.25,
  
  units = "in",
  
  dpi = 240,
  
  bg = icabr_bg
)
