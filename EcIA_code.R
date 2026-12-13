library(dplyr)
library(tidyr)
library(vegan)
library(tibble)
library(forcats)
library(viridis) #colour blind friendly
library(patchwork)
library(colorspace)

#PLANTS
#Figure 1: this is a bar graph of species richness
north_species <- vegData %>% 
  filter(slope == "north") %>% #This filters for species on the north slope
  pull(species) %>% #This extracts the species column
  unique() %>% #This keeps only unique species
  sort() #This sorts them alphabetically

south_species <- vegData %>%
  filter(slope == "south") %>% #This filters for species on the south slope
  pull(species) %>%
  unique() %>%
  sort()

north_count <- length(north_species) #this counts number of species and stores it
south_count <- length(south_species)

species_counts <- data.frame(
  slope = c("north", "south"),
  count = c(length(north_species), length(south_species)) #this creates a sumamry table with one row per slope
)

ggplot(species_counts, aes(x = slope, y = count, fill = slope)) +
  geom_col() + #this makes bars
  geom_text(aes(label = count), vjust = -0.5) + #this adds the value above each bar
  scale_x_discrete(labels = c( 
    "north" = "Northern plot",
    "south" = "Southern plot"
  )) + #this renames the slopes
  scale_fill_manual(values = c(
    "north" = "darkgreen",
    "south" = "palegreen3"
  )) + #this assigns colours
  labs(x = "", y = "Species richness") +
  theme_classic() +
  theme(legend.position = "none") #this removes the legeneds because it is redundant


#Figure 2: this is a plot of species presence (Yes/No) on each slope
comp_ns_veg <- vegData %>%
  filter(slope %in% c("north", "south")) %>% #this takes all the north and south rows
  distinct(slope, species) %>% #and only keeps unique pairings
  mutate(present = 1) #and add '1' to indicate species presence

comp_ns_veg <- comp_ns_veg %>% 
  filter(!is.na(species)) #this removes rows where species was not identified

all_combos_veg <- expand.grid(
  slope = c("north", "south"),
  species = unique(comp_ns_veg$species) #this creates all possible combinations of species and slope (e.g is any given species present or absent)
)

comp_ns_veg_full <- all_combos_veg %>%
  left_join(comp_ns_veg, by = c("slope", "species")) %>% #this joins comp_ns_veg to all_combos_veg
  mutate(present = ifelse(is.na(present), 0, present)) #and converts missing values to '0' for absence

comp_ns_veg_full <- comp_ns_veg_full %>%
  mutate(species = factor(species, levels = rev(sort(unique(species))))) #this orders the species in reverse alphabetical order

comp_ns_veg_full <- comp_ns_veg_full |> #this assigns a colour to each point on the plot
  dplyr::mutate(point_col = dplyr::case_when(
    present == 1 & slope == "north" ~ "darkgreen", #darkgreen for species present on north
    present == 1 & slope == "south" ~ "palegreen3", #palegreen3 for species present on south
    TRUE ~ "grey80" #grey for species absent on wither slope
  ))

occurenceVeg <- ggplot(comp_ns_veg_full, aes(x = slope, y = species, colour = point_col)) + #this makes a presence/absence plot of species by slope
  geom_point(size = 3) +
  scale_colour_identity(guide = "none") +
  scale_x_discrete(labels = c(
    "north" = "Northern plot",
    "south" = "Southern plot"
  )) +
  labs(x = "", y = "", title = "") +
  theme_classic() 


#Figure 3: this is a species accumulation curve for north and south slope
north_data <- vegData %>%
  filter(slope == "north") %>% #this filters for the north slope
  distinct(eventID, species) #and keeps unique combinations of eventID and species 

comm <- north_data %>%
  mutate(present = 1) %>% #this converts north_data from long format to a community matrix, where rows = eventID, columns = species and values = 1 if present or 0 if absent
  pivot_wider(
    names_from = species,
    values_from = present,
    values_fill = 0
  )

comm_mat <- comm %>%
  column_to_rownames("eventID") %>% #this creates the matrix 
  as.matrix()

spec_acc <- specaccum(comm_mat, method = "random", permutations = 100) #this creates a species accumulation curve using randomised sample order and 100 permutations

south_data <- vegData %>%
  filter(slope == "south") %>% #this filters for south slope
  distinct(eventID, species) #and keeps combinations of eventID and species

commS <- south_data %>%
  mutate(present = 1) %>% #this converts north_data from long format to a community matrix, where rows = eventID, columns = species and values = 1 if present or 0 if absent
  pivot_wider(
    names_from = species,
    values_from = present,
    values_fill = 0
  )

comm_matS <- commS %>%
  column_to_rownames("eventID") %>% #this creates the matrix 
  as.matrix()

spec_accS <- specaccum(comm_matS, method = "random", permutations = 100) #this creates a species accumulation curve using randomised sample order and 100 permutations


par(mfrow = c(1, 2)) #this creates a side by side plotting window

plot(spec_acc,
     xlab = "Number of samples",
     ylab = "Accumulated species",
     main = "Northern plot") #this plots the north slope species accumulation curve

plot(spec_accS,
     xlab = "Number of samples",
     ylab = "Accumulated species",
     main = "Southern plot") #this plots the south slope species accumulation curve

#-------------------------------------------------------------------------------
#INVERTEBRATES 

#Figure 4: this is a horizontal bar graph of order counts coloured by habitat
orderCount <- invertData %>%
  group_by(habitat, slope, order) %>% #groups the data by these three columns
  summarise(total_count = sum(count, na.rm = TRUE), #sums count for each group, should ignore NAs
            .groups = "drop")

orderCount <- orderCount %>% #removes some NAs in order column which slipped through
  filter(!is.na(order))

habitat_levels <- sort(unique(orderCount$habitat)) #this gets unique habitat types
habitat_pal <- setNames(viridis(length(habitat_levels), option = "D"), habitat_levels) #and creates a named colour palette for them so that colours are consistent foir habitats across the following plots

habitat_labels <- c(
  "acid_grassland" = "Acid grassland",
  "bog" = "Bog",
  "bracken" = "Bracken",
  "heathland" = "Heathland",
  "moth_trapping" = "Moth trapping",
  "scrub" = "Scrub",
  "woodland" = "Woodland"
) #this remanes the habitat types formally for the plots

north_plot <- orderCount %>% #this makes a horizontal bar chart showing order coloured by habitat
  filter(slope == "north", !is.na(order)) %>%
  mutate(
    order = forcats::fct_reorder(order, total_count, .fun = sum), #this sorts the orders by abundance
    habitat = factor(habitat, levels = names(habitat_labels))
  ) %>%
  ggplot(aes(y = order, x = total_count, fill = habitat)) +
  geom_col(colour = "white", linewidth = 0.3) + #this draws the bars, separating colours by a white line to make it easier to read
  scale_fill_manual(
    values = habitat_pal,
    breaks = names(habitat_labels),
    labels = habitat_labels
  ) +
  labs(y = "", x = "Count", fill = "Habitat", title = "Northern plot") +
  scale_x_continuous(limits = c(0, 150)) + #this standardises the x axis on both plots 
  theme_classic()

south_plot <- orderCount %>% #this does the same for the soth slope
  filter(slope == "south", !is.na(order)) %>%
  mutate(
    order = forcats::fct_reorder(order, total_count, .fun = sum),
    habitat = factor(habitat, levels = names(habitat_labels))
  ) %>%
  ggplot(aes(y = order, x = total_count, fill = habitat)) +
  geom_col(colour = "white", linewidth = 0.3) +
  scale_fill_manual(
    values = habitat_pal,
    breaks = names(habitat_labels),
    labels = habitat_labels
  ) +
  labs(y = "", x = "Count", fill = "Habitat", title = "Southern plot") +
  scale_x_continuous(limits = c(0, 150)) +
  theme_classic()

north_plot + south_plot #shows the plots next to each other


#Figure 6: this is a bar graph of count and richness of mouth trapping results
MT <- invertData %>%
  filter(habitat == "moth_trapping") %>% #this filters for mouth trapping data
  group_by(slope) %>% #for each slope gives the number of species and organism count
  summarise(
    num_species = n_distinct(species),
    total_count = sum(count, na.rm = TRUE),
    .groups = "drop"
  )

north_moths <- MT %>%
  filter(slope == "north") %>% #this filters for north slope
  pivot_longer(
    cols = c(num_species, total_count),
    names_to = "metric",
    values_to = "value"
  ) %>% #this converts the summary table into long format so both metrics can be plotted in one chart
  mutate(metric = recode(metric,
                         num_species = "Species richness",
                         total_count = "Organism count"))

north_plot2 <- ggplot(north_moths, aes(x = metric, y = value, fill = metric)) + #this plots for the north slope
  geom_col() + #this creates the bars
  geom_text(aes(label = value), vjust = -0.3) + #this adds the value above them
  labs(
    x = NULL,
    y = "Count",
    title = "Northern plot"
  ) +
  scale_fill_manual(values = c(
    "Organism count" = "darkgreen",
    "Species richness" = "darkgreen"
  )) + #this set colour to darkgreen for north slope
  scale_y_continuous(limits = c(0, 105)) + #this set axis length so it is the same in both
  theme_classic() +
  theme(legend.position = "none") #this removes the legend

south_moths <- MT %>% #this does the same as above for the south slope
  filter(slope == "south") %>%
  pivot_longer(
    cols = c(num_species, total_count),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(metric = recode(metric,
                         num_species = "Species richness",
                         total_count = "Organism count"))

south_plot2 <- ggplot(south_moths, aes(x = metric, y = value, fill = metric)) + #and this plots for the south slope
  geom_col() +
  geom_text(aes(label = value), vjust = -0.3) +
  labs(
    x = NULL,
    y = "",
    title = "Southern plot"
  ) +
  scale_fill_manual(values = c(
    "Organism count" = "palegreen3",
    "Species richness" = "palegreen3"
  )) +
  scale_y_continuous(limits = c(0, 105)) +
  theme_classic() +
  theme(legend.position = "none")

north_plot2 + south_plot2 #this puts the plots side by side


#Figure 7: this is a plot of presence (Yes/No) of species from moth trapping
MTspeciesCounts <- invertData %>%
  filter(habitat == "moth_trapping") %>% #filter for moth_trapping
  group_by(slope, species, order) %>% #group by slope and species
  summarise(total_count = sum(count, na.rm = TRUE), #sum count
            .groups = "drop")

species_order_MT <- MTspeciesCounts %>% #this creates a lookup table linking species to order
  filter(slope %in% c("north", "south")) %>%
  drop_na(species, order) %>%
  distinct(species, order)

comp_ns_MT <- MTspeciesCounts %>% #this creates a presence table for slope-species combinations
  filter(slope %in% c("north", "south")) %>%
  drop_na(slope, species, order) %>%
  distinct(slope, species, order) %>%
  mutate(present = 1) #and assigns '1' for presence

all_combos_MT <- expand.grid(
  slope = c("north", "south"),
  species = species_order_MT$species #this creates all possible combinations of species and slope
) %>%
  left_join(species_order_MT, by = "species") #this adds the order for each species

comp_ns_MT_full <- all_combos_MT %>%
  left_join(comp_ns_MT, by = c("slope", "species", "order")) %>% #this adds comp_ns_MT to all_combos_MT
  mutate(present = ifelse(is.na(present), 0, present)) %>% #and adds '0' for absence where there are missing values
  arrange(order, species) %>%
  mutate(species = factor(species, levels = unique(species)))

occurenceMTlepidoptera <- comp_ns_MT_full %>% #this plots the presence/absence data
  filter(order == "Lepidoptera") %>% #this filters for Lepidoptera
  mutate(
    species = factor(species, levels = rev(sort(unique(species)))),
    point_col = case_when(
      present == 1 & slope == "north" ~ "darkgreen", #this set colour for presence north slope
      present == 1 & slope == "south" ~ "palegreen3", #this sets colours for presence south slope
      TRUE ~ "grey80" #this sets colour for absence 
    )
  ) %>%
  ggplot(aes(x = slope, y = species)) + #this makes the plot
  geom_point(aes(colour = point_col), size = 3) +
  scale_colour_identity(guide = "none") +
  scale_x_discrete(labels = c(
    "north" = "Northern plot",
    "south" = "Southern plot"
  )) +
  labs(
    x = "",
    y = "",
    title = "Lepidoptera"
  ) +
  theme_classic()

occurenceMTotherOrders <- comp_ns_MT_full %>% #this does the same but filters for the other orders
  filter(order %in% c("Coleoptera", "Dermaptera", "Diptera", "Hymenoptera", "Psocodea")) %>%
  mutate(
    species = factor(species, levels = rev(sort(unique(species)))),
    point_col = case_when(
      present == 1 & slope == "north" ~ "darkgreen",
      present == 1 & slope == "south" ~ "palegreen3",
      TRUE ~ "grey80"
    )
  ) %>%
  ggplot(aes(x = slope, y = species)) +
  geom_point(aes(colour = point_col), size = 3) +
  scale_colour_identity(guide = "none") +
  scale_x_discrete(labels = c(
    "north" = "Northern plot",
    "south" = "Southern plot"
  )) +
  labs(
    x = "",
    y = "",
    title = "Coleoptera, Dermaptera, Diptera and Hymenoptera"
  ) +
  theme_classic()

occurenceMTlepidoptera / occurenceMTotherOrders #this stacks the plots


#Figure 5: this is a bar graph of order richness by habitat AND a stacked bar graph of order relative abundance by habitat
north_orders <- orderCount %>% #this filters for north
  filter(slope == "north") %>%
  group_by(habitat) %>% #this groups by habitat
  summarise(n_orders = n_distinct(order), .groups = "drop") #this counts how many orders occur in each habitat

south_orders <- orderCount %>% 
  filter(slope == "south") %>% #this filters for south and then does the same
  group_by(habitat) %>%
  summarise(n_orders = n_distinct(order), .groups = "drop")

northPlot2 <- ggplot(north_orders, aes(x = habitat, y = n_orders)) + #this plots richness by habitat for the north slope
  geom_col(fill = "darkgreen") +
  scale_x_discrete(labels = c(
    "acid_grassland" = "Acid grassland",
    "bog" = "Bog",
    "bracken" = "Bracken",
    "heathland" = "Heathland",
    "moth_trapping" = "Moth trapping",
    "woodland" = "Woodland"
  )) + #this sets the labels on the x axis
  scale_y_continuous(limits = c(0, 8)) + #this sets the height of the y axis
  labs(
    title = "Northern plot",
    x = "",
    y = "Order richness"
  ) +
  theme_classic()

southPlot2 <- ggplot(south_orders, aes(x = habitat, y = n_orders)) + #this does the same for south slope
  geom_col(fill = "palegreen3") +
  scale_x_discrete(labels = c(
    "acid_grassland" = "Acid grassland",
    "bog" = "Bog",
    "bracken" = "Bracken",
    "moth_trapping" = "Moth trapping",
    "scrub" = "Scrub",
    "woodland" = "Woodland"
  )) +
  labs(
    title = "Southern plot",
    x = "",
    y = "Order richness"
  ) +
  theme_classic()

northPlot2 + southPlot2 #this shows the plots side by side

#this makes the relative abundance part of Figure 5

order_levels <- sort(unique(orderCount$order))#this creates a list of all order names

order_cols <- setNames(
  viridisLite::viridis(length(order_levels), option = "D"),
  order_levels
)#this creates a colour palette for orders so it is consistent between plots

north_order_counts <- orderCount %>%
  filter(slope == "north") %>% #this filters for north
  mutate(order = factor(order, levels = order_levels)) %>% #this sets order to a fixed level order
  group_by(habitat) %>%
  mutate(prop = total_count / sum(total_count, na.rm = TRUE)) %>% #this calculates each order's proportion within habitat
  ungroup()

south_order_counts <- orderCount %>%
  filter(slope == "south") %>% #this filters for south and then does the same
  mutate(order = factor(order, levels = order_levels)) %>%
  group_by(habitat) %>%
  mutate(prop = total_count / sum(total_count, na.rm = TRUE)) %>%
  ungroup()

south_order_counts <- south_order_counts %>%
  filter(!is.na(order)) #this filters out some NAs

order_nums <- setNames(seq_along(order_levels), order_levels) #this assigns each order a number label to make colours easier to read on plot

northPlot1 <- ggplot(north_order_counts, aes(x = habitat, y = total_count, fill = order)) + #this makes a stacked bar chart of relative abundance of orders within each habitat for the north slope
  geom_col(position = "fill", colour = "white", linewidth = 0.3) + #this set bar proportion using 'fill' and adds a white line between colours to make them easier to read
  geom_text(
    aes(label = order_nums[order]), #this add the assigned order numbers
    position = position_fill(vjust = 0.5),
    colour = "white", 
    size = 3
  ) +
  scale_fill_manual(
    values = order_cols,
    breaks = order_levels,
    labels = paste0(seq_along(order_levels), ": ", order_levels),
    drop = TRUE
  ) +
  scale_y_continuous(labels = scales::percent) + #this show % on y axis
  scale_x_discrete(labels = c(
    "acid_grassland" = "Acid grassland",
    "bog" = "Bog",
    "bracken" = "Bracken", 
    "heathland" = "Heathland", 
    "moth_trapping" = "Moth trapping",
    "woodland" = "Woodland"
  )) + #this resets x axis labels
  labs(
    title = "Northern plot",
    x = "",
    y = "Relative abundance (%)",
    fill = "Order"
  ) +
  theme_classic()

southPlot1 <- ggplot(south_order_counts, aes(x = habitat, y = total_count, fill = order)) + #this does the same for south
  geom_col(position = "fill", colour = "white", linewidth = 0.3) +
  geom_text(
    aes(label = order_nums[order]),
    position = position_fill(vjust = 0.5),
    colour = "white",
    size = 3
  ) +
  scale_fill_manual(
    values = order_cols,
    breaks = order_levels,
    labels = paste0(seq_along(order_levels), ": ", order_levels),
    drop = TRUE
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(labels = c(
    "acid_grassland" = "Acid grassland",
    "bog" = "Bog",
    "bracken" = "Bracken",
    "moth_trapping" = "Moth trapping",
    "scrub" = "Scrub", 
    "woodland" = "Woodland"
  )) +
  labs(
    title = "Southern plot",
    x = "",
    y = "Relative abundance (%)",
    fill = "Order"
  ) +
  theme_classic()

((northPlot2 | southPlot2) /
    (northPlot1 | southPlot1)) +
  plot_annotation(tag_levels = "a") +
  plot_layout(guides = "collect", widths = c(1, 1), heights = c(1, 1)) &
  theme(legend.position = "bottom") #this takes the last four plots made and shows them together

#-------------------------------------------------------------------------------
#BATS AND BIRDS

#Figure 8: this is a bar plot of bat and bird species richness
speciesCount <- bbData %>%
  filter(basisOfRecord == "AudioMoth") %>% #this filters for audiomoth records
  group_by(slope, habitat, elevation, period,birdOrBat, species) %>% #groups the data by these columns
  summarise(total_count = sum(count, na.rm = TRUE), #sums count for each group, should ignore NAs
            .groups = "drop")

speciesCount <- speciesCount %>% #removes some NAs in order column which slipped through
  filter(!is.na(species))

richness_north <- speciesCount %>%
  filter(slope == "north", birdOrBat %in% c("bird", "bat")) %>% #filters for north and bird, bat
  group_by(birdOrBat) %>%
  summarise(species_richness = n_distinct(species), .groups = "drop") #and calculate the species richness of birds and bats

richness_south <- speciesCount %>%
  filter(slope == "south", birdOrBat %in% c("bird", "bat")) %>% #this does the same for the south slope
  group_by(birdOrBat) %>%
  summarise(species_richness = n_distinct(species), .groups = "drop")

SWbirdBatRichness <- ggplot(richness_north, aes(x = birdOrBat, y = species_richness, fill = birdOrBat)) +
  geom_col(width = 0.6) + #this plots the richness for bats and birds on the north slope
  geom_text(aes(label = species_richness), vjust = -0.5, size = 4) + #this add the values above the bars
  scale_fill_manual(values = c("darkgreen", "darkgreen")) + #this sets the colour of the north slope
  labs(
    x = "",
    y = "Species richness",
    title = "Northern plot",
    fill = "Group"
  ) +
  scale_y_continuous(limits = c(0, 33)) + #this sets the y axis length 
  theme_classic() +
  theme(legend.position = "none") #this removes redundant legend

NEbirdBatRichness <- ggplot(richness_south, aes(x = birdOrBat, y = species_richness, fill = birdOrBat)) +
  geom_col(width = 0.6) + #this does the same for the sout slope
  geom_text(aes(label = species_richness), vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("palegreen3", "palegreen3")) +
  labs(
    x = "",
    y = "Species richness",
    title = "Southern plot",
    fill = "Group"
  ) +
  scale_y_continuous(limits = c(0, 33)) +
  theme_classic() +
  theme(legend.position = "none")

SWbirdBatRichness + NEbirdBatRichness #this puts both plopts side by side


#Figure  9: this is plot of species presence (Yes/No) of bat and bird species
#for bats
comp_ns_bat <- speciesCount %>%
  filter(birdOrBat == "bat", slope %in% c("north", "south")) %>% #this filters for bat and north, south
  distinct(slope, species) %>% #this keeps unique slope-species combinations
  mutate(present = 1) #and add '1' for presence.

all_combos_bat <- expand.grid(
  slope = c("north", "south"),
  species = unique(comp_ns_bat$species) #this expands to all combinations of species-slope
)
 
comp_ns_bat_full <- all_combos_bat %>%
  left_join(comp_ns_bat, by = c("slope", "species")) %>% #this joins comp_ns_bat to all_combos_bat
  mutate(present = ifelse(is.na(present), 0, present)) #this add '0' for absence

comp_ns_bat_full <- comp_ns_bat_full %>%
  mutate(species = factor(species, levels = rev(sort(unique(species))))) #this shows the species in reverse alphabetical order

comp_ns_bat_full <- comp_ns_bat_full %>%
  mutate(point_col = case_when(
    present == 1 & slope == "north" ~ "darkgreen", #this sets north presence to darkgreen
    present == 1 & slope == "south" ~ "palegreen3", #this sets south presence to palegreen3
    TRUE ~ "grey80" #this sets absence to grey
  ))

occurenceBats <- ggplot(comp_ns_bat_full, aes(x = slope, y = species, colour = point_col)) +
  geom_point(size = 3) + #this makes the species presence/absence plot
  scale_colour_identity(guide = "none") +
  scale_x_discrete(labels = c(
    "north" = "Northern plot",
    "south" = "Southern plot"
  )) +
  labs(
    x = "",
    y = "",
    title = "Bats"
  ) +
  theme_classic()

#for birds: this is the same as for bats but filtering for == "bird"
comp_ns_bird <- speciesCount %>%
  filter(birdOrBat == "bird", slope %in% c("north", "south")) %>%
  distinct(slope, species) %>%
  mutate(present = 1)

all_combos <- expand.grid(
  slope = c("north", "south"),
  species = unique(comp_ns_bird$species)
)

comp_ns_bird_full <- all_combos %>%
  left_join(comp_ns_bird, by = c("slope", "species")) %>%
  mutate(present = ifelse(is.na(present), 0, present))

comp_ns_bird_full <- comp_ns_bird_full %>%
  mutate(species = factor(species, levels = rev(sort(unique(species)))))

comp_ns_bird_full <- comp_ns_bird_full %>%
  mutate(point_col = case_when(
    present == 1 & slope == "north" ~ "darkgreen",
    present == 1 & slope == "south" ~ "palegreen3",
    TRUE ~ "grey80"
  ))

occurenceBirds <- ggplot(comp_ns_bird_full, aes(x = slope, y = species, colour = point_col)) +
  geom_point(size = 3) +
  scale_colour_identity(guide = "none") +
  scale_x_discrete(labels = c(
    "north" = "Northern plot",
    "south" = "Southern plot"
  )) +
  labs(
    x = "",
    y = "",
    title = "Birds"
  ) +
  theme_classic()

occurenceBats / occurenceBirds #this stacks the plots


#Figure 10: this is a species accumulation curve from bat and bird data
#this is a repeat of the previous species accumulation curve but includes bats and birds instead
north_data <- bbData %>%
  filter(slope == "north") %>%
  group_by(eventID, species) %>%
  summarise(count = sum(count, na.rm = TRUE), .groups = "drop")

comm <- north_data %>%
  pivot_wider(
    names_from = species,
    values_from = count,
    values_fill = 0
  )

comm_mat <- comm %>%
  column_to_rownames("eventID") %>%
  as.matrix()

comm_pa <- ifelse(comm_mat > 0, 1, 0)

spec_acc <- specaccum(comm_pa, method = "random", permutations = 100)


south_data <- bbData %>%
  filter(slope == "south") %>%
  group_by(eventID, species) %>%
  summarise(count = sum(count, na.rm = TRUE), .groups = "drop")

commS <- south_data %>%
  pivot_wider(
    names_from = species,
    values_from = count,
    values_fill = 0
  )

comm_matS <- commS %>%
  column_to_rownames("eventID") %>%
  as.matrix()

comm_paS <- ifelse(comm_matS > 0, 1, 0)

spec_accS <- specaccum(comm_paS, method = "random", permutations = 100)

par(mfrow = c(1, 2))

plot(spec_acc,
     xlab = "Number of samples",
     ylab = "Accumulated species",
     main = "Northern plot")

plot(spec_accS,
     xlab = "Number of samples",
     ylab = "Accumulated species",
     main = "Southern plot")


#code supported with assistance from the Edinburgh Language Model (ELM)
