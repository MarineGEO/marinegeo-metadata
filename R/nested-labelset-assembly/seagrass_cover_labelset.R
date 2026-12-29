# See data.tree vignette https://cran.r-project.org/web/packages/data.tree/vignettes/data.tree.html

# Seagrass cover tree. Top-level categories:
#   Vegetation (the full vegetation tree: "Seagrass" and "Algae" as primary groups)
#   Sessile invertebrates (taxa autofilled from the taxonomic lookup)
#   No species observed

library(data.tree)
library(tidyverse)

taxa_df <- read_csv(list.files("taxonomy-and-functional-groups/taxonomic-lookup/", full.names = T))

source("R/taxonomic-lookup-updates/taxonomy_helpers.R")

classifications_df <- get_wide_form_taxonomy(taxa_df)

taxa_tree <- get_taxonomic_tree(taxa_df)
print(taxa_tree, "scientific_id", "rank")
taxa_tree_df <- ToDataFrameNetwork(taxa_tree, "scientific_id", "rank", direction = "descend")

seagrass_cover <- Node$new("Seagrass Cover", scientific_id = "PROTOCOL:SEAGRASS-COVER")

# Vegetation ####

# Kept identical to the vegetation labelset (vegetation_functional_tree.R), so
# that every vegetation ID is also enrolled here.
vegetation <- seagrass_cover$AddChild("Vegetation",
                                      scientific_id = "FUNCTIONAL:VEGETATION",
                                      definition = "Aquatic micro- and macroscopic photosynthetic organisms growing in or near water")

### Seagrass ####

# Seagrass, defined inclusively (Seagrass = SAV, here).
sav <- vegetation$AddChild("Seagrass",
                           scientific_id = "FUNCTIONAL:SAV",
                           type = "primary",
                           definition = "Rooted, vascular plants that grow underwater or just up to the water's surface, often forming large stands or beds.")

nonmarine_sav <- sav$AddChild("Non-marine SAV",
                              scientific_id = "FUNCTIONAL:NONMARINESAV",
                              definition = "SAV species found primarily in brackish to freshwater habitats.")

ids <- c("Potamogetonaceae", "Ruppiaceae")
lapply(ids, function(x){
  new_node <- Clone(FindNode(taxa_tree, x))
  nonmarine_sav$AddChildNode(new_node)
})

seagrass <- sav$AddChild("Marine Seagrass",
                         scientific_id = "FUNCTIONAL:SEAGRASS",
                         definition = "SAV species found in brackish to saline marine environments.")

ids <- c("Cymodoceaceae", "Hydrocharitaceae", "Posidoniaceae", "Zosteraceae")
lapply(ids, function(x){
  new_node <- Clone(FindNode(taxa_tree, x))
  seagrass$AddChildNode(new_node)
})

### Algae ####
algae <- vegetation$AddChild("Algae",
                             scientific_id = "FUNCTIONAL:ALGAE",
                             type = "primary",
                             definition = "Plantlike photosynthetic organisms, from single-celled to large, multicellular marine algae.")

macroalgae <- algae$AddChild("Macroalgae", scientific_id = "FUNCTIONAL:MACROALGAE")

# Green Algae
green_algae <- macroalgae$AddChild("Green Algae", scientific_id = "FUNCTIONAL:GREEN_ALGAE")

ids <- "Chlorophyta"
lapply(ids, function(x){
  new_node <- Clone(FindNode(taxa_tree, x))
  green_algae$AddChildNode(new_node)
})

calcified_green_algae <- green_algae$AddChild("Green calcified algae", scientific_id = "FUNCTIONAL:GREEN_ALGAE_CALCIFIED")

# Red Algae
red_algae <- macroalgae$AddChild("Red Algae", scientific_id = "FUNCTIONAL:RED_ALGAE")

ids <- "Rhodophyta"
lapply(ids, function(x){
  new_node <- Clone(FindNode(taxa_tree, x))
  red_algae$AddChildNode(new_node)
})

# Additional node for red branching macroalgae, no taxonomic assumptions
red_algae$AddChild("Red branching macroalgae", scientific_id = "FUNCTIONAL:RED_BRANCHING_MACROALGAE")

# Brown Algae
brown_algae <- macroalgae$AddChild("Brown Algae", scientific_id = "FUNCTIONAL:BROWN_ALGAE")

ids <- "Phaeophyceae"
lapply(ids, function(x){
  new_node <- Clone(FindNode(taxa_tree, x))
  brown_algae$AddChildNode(new_node)
})

# Other algae: Cyanobacteria (including Dapis pleousa, Lyngbya sp)
ids <- "Cyanobacteria"
lapply(ids, function(x){
  new_node <- Clone(FindNode(taxa_tree, x))
  algae$AddChildNode(new_node)
})

filamentous_algae <- algae$AddChild("Filamentous Algae", scientific_id = "FUNCTIONAL:FILAMENTOUS_ALGAE")

# Sessile invertebrates ####

# Attached or tube-dwelling invertebrates that occupy cover the way vegetation
# does. Groups follow the fouling and oyster density trees. Each group is named
# at the rank that defines it; only groups present in the taxonomic lookup are
# enrolled, so a group (e.g. Brachiopoda) joins automatically once its first
# taxon is added to the lookup.

# Taxa named in `groups` (a list of rank -> names) that are present in the
# taxonomic lookup, in the order given.
present_taxa <- function(groups){
  ranks <- intersect(names(groups), names(classifications_df))
  imap(groups[ranks], function(group_names, rank){
    intersect(group_names, classifications_df[[rank]])
  }) %>%
    unlist(use.names = FALSE)
}

add_taxa <- function(parent, ids){
  lapply(ids, function(x){
    new_node <- Clone(FindNode(taxa_tree, x))
    parent$AddChildNode(new_node)
  })
}

sessile_inverts <- seagrass_cover$AddChild("Sessile invertebrates",
                                           scientific_id = "FUNCTIONAL:SESSILE_INVERTEBRATES",
                                           type = "primary",
                                           definition = "Invertebrates that live permanently attached to the substrate or to other organisms, including tube-dwelling polychaetes.")

### Sponges ####

# Same ID as the fouling tree's "sponges" group (observation labels "sponge", "spg")
sponges <- sessile_inverts$AddChild("Sponges",
                                    scientific_id = "FUNCTIONAL:SPONGE",
                                    definition = "Sponges (phylum Porifera).")

add_taxa(sponges, present_taxa(list(Phylum = c("Porifera"))))

### Tube worms ####

# Observation label "tube worms"
tube_worms <- sessile_inverts$AddChild("Tube worms",
                                       scientific_id = "FUNCTIONAL:TUBE_WORMS",
                                       definition = "Tube-building polychaetes.")

add_taxa(tube_worms, present_taxa(list(
  Family = c("Serpulidae", "Spirorbidae", "Sabellidae", "Sabellariidae")
)))

### Other sessile invertebrates ####

add_taxa(sessile_inverts, present_taxa(list(
  Phylum = c("Bryozoa", "Brachiopoda", "Entoprocta"),
  Subphylum = c("Anthozoa"), # Corals and anemones (Cnidaria). Scyphozoa (jellyfish) excluded.
  Class = c("Hydrozoa", "Ascidiacea"), # Hydroids; sea squirts (not pelagic tunicates)
  Subclass = c("Cirripedia"), # Barnacles
  Family = c("Ostreidae", "Isognomonidae", "Mytilidae", # Attached bivalves
             "Vermetidae"), # Worm snails
  Genus = c("Crepidula") # Slipper snails
)))

# No species observed ####

# FUNCTIONAL:BARE is the observation lookup ID for "no species observed"
no_species <- seagrass_cover$AddChild("No species observed",
                                      scientific_id = "FUNCTIONAL:BARE",
                                      type = "primary",
                                      definition = "No organisms observed in the sampling unit.")

# Verify enrollment:
# View(print(seagrass_cover, "scientific_id", "type", "rank", limit = NULL))

output_network_df <- ToDataFrameNetwork(seagrass_cover, "scientific_id", "type", "code", "rank", "definition", direction = "descend")

output_network_df %>%
  mutate(tree_name = "seagrass_cover") %>%
  write_csv("taxonomy-and-functional-groups/nested-labelsets/seagrass_cover.csv")
