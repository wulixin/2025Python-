

library(palmerpenguins)
library(dplyr)

glimpse(penguins)

library(tidyr)
library(ggplot2)
library(tintin)

# Create quantile-based bins (wider bins)
n_bins <- 5  # number of quantile bins

d <- penguins %>%
  drop_na(body_mass_g, species) %>%
  mutate(body_mass_d = cut(body_mass_g, breaks = 4, dig.lab = 6)) %>%
  group_by(species, body_mass_d) %>%
  count()

d


square_size <- 5  # square = 5 observations

d_squares <- d %>%
  mutate(
    full_squares = n %/% square_size,          # number of full squares
    remainder = n %% square_size,              # remaining observations
    partial_height = remainder / square_size   # height of partial square
  )

# Create full squares
full_squares_df <- d_squares %>%
  filter(full_squares > 0) %>%
  uncount(full_squares) %>%
  group_by(species, body_mass_d) %>%
  mutate(square_id = row_number() - 1,
         y = square_id + 0.5,
         height = 1,
         square_type = "full") %>%
  ungroup()

# Create partial squares
partial_squares_df <- d_squares %>%
  filter(remainder > 0) %>%
  mutate(square_id = full_squares,
         y = full_squares + partial_height/2,
         height = partial_height,
         square_type = "partial")

# Combine both
d_squares <- bind_rows(full_squares_df, partial_squares_df)

# Create Tetris-style column plot with grouped squares
ggplot(d_squares, aes(x = body_mass_d, y = y, fill = species)) +
  geom_tile(aes(height = height), width = 0.9, color = "white", linewidth = 0.5) +
  scale_x_discrete(name = "Body mass intervals") +
  scale_y_continuous(name = paste0("Count (each full square = ", square_size, " penguins)"), 
                     expand = expansion(add = 0)) +
  scale_fill_tintin_d(option = "the black island", direction = -1) +
  labs(title = "Column plot with grouped squares") +
  facet_wrap(~species) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
