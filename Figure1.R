library(tidyverse)
library(igraph)
library(readxl)

#read data for  analysis
case_data <- read_excel("")
transmission_pairs <- read_excel("")

# Arts centre  Mansion
arts_centre_cluster <- read_excel("")
mansion_cluster <- read_excel("")

# Arts centre
nodes_arts <- enframe(c(arts_centre_cluster$from, arts_centre_cluster$to)) %>%
  dplyr::select(value) %>%
  distinct() %>%
  transmute(id = value, label = value, to = value) %>%
  left_join(., arts_centre_cluster, by = 'to') %>%
  dplyr::select(id, cluster.risk) %>%
  mutate(color = case_when(cluster.risk == '2' ~ '#EEC085',  
                           cluster.risk == '1' ~ '#69AA80',  
                           cluster.risk == '3' ~ '#DD5F5D', 
                           TRUE ~ '#606060'),   # 
         size = case_when(
           is.na(cluster.risk) ~ 10,  
           TRUE ~ 7                 
         )
  ) %>%
  distinct()

network_arts <- arts_centre_cluster %>%
  mutate(source = from, target = to) %>%
  dplyr::select(source, target) %>%
  as.data.frame() %>%
  graph_from_data_frame()


V(network_arts)$color <- scales::alpha(nodes_arts %>% pull(color))  # 
V(network_arts)$size <- nodes_arts %>% pull(size)  # 
V(network_arts)$frame.color <- "black"
V(network_arts)$shape <- 'circle'


E(network_mansion)$color <- scales::alpha("gray")  # 
E(network_mansion)$arrow.size <- 0.8  # 

gp_arts <- layout_with_graphopt(network_arts, charge=-0.005, spring.length = 0)
plot(network_arts, 
     edge.arrow.size = .2,
     vertex.label = NA,
     layout = gp_arts)

# Mansion
nodes_mansion <- enframe(c(mansion_cluster$from, mansion_cluster$to)) %>%
  dplyr::select(value) %>%
  distinct() %>%
  transmute(id = value, label = value, to = value) %>%
  left_join(., mansion_cluster, by = 'to') %>%
  dplyr::select(id, cluster.risk) %>%
  mutate(color = case_when(cluster.risk == '2' ~ '#EEC085',  # 
                           cluster.risk == '1' ~ '#69AA80',  #
                           cluster.risk == '3' ~ '#DD5F5D', 
                           TRUE ~ '#606060'),   # 
         size = case_when(
           is.na(cluster.risk) ~ 10,  # 
           TRUE ~ 7                  # 
         )
  ) %>%
  distinct()

network_mansion <- mansion_cluster %>%
  mutate(source = from, target = to) %>%
  dplyr::select(source, target) %>%
  as.data.frame() %>%
  graph_from_data_frame()

V(network_mansion)$color <- nodes_mansion %>% pull(color)
V(network_mansion)$size <- nodes_mansion %>% pull(size)  # 
V(network_mansion)$frame.color <- "black"
V(network_mansion)$shape <- 'circle'

gp_mansion <- layout_with_graphopt(network_mansion, charge=-0.005, spring.length = 0)
plot(network_mansion, 
     edge.arrow.size = .2,
     vertex.label = NA,
     layout = gp_mansion)


# Other
other_clusters <- transmission_pairs %>%
  filter(cluster.id != 141, cluster.id != 142) %>%
  dplyr::select(infector.case, infectee.case, cluster.risk, pair.type)

infectee <- transmission_pairs %>%
  dplyr::select(infector.case, infectee.case) %>%
  gather() %>%
  filter(key == 'infectee.case')

infector <-  transmission_pairs %>%
  dplyr::select(infector.case, infectee.case) %>%
  gather() %>%
  filter(key == 'infector.case')

infectors_only <- infector %>%
  left_join(., infectee, by = 'value') %>%
  filter(is.na(key.y)) %>%
  dplyr::select(value) %>%
  distinct()

source_imported <- other_clusters %>%
  dplyr::select(infector.case, pair.type) %>%
  filter(infector.case %in% infectors_only$value) %>%
  mutate(id = infector.case) %>%
  dplyr::select(-infector.case) %>%
  filter(pair.type == "imported") %>%
  dplyr::select(id, pair.type)

network_other <- other_clusters %>%
  mutate(source = infector.case, target = infectee.case) %>%
  dplyr::select(source, target) %>%
  as.data.frame() %>%
  graph_from_data_frame()

nodes_other <- enframe(c(other_clusters$infector.case, other_clusters$infectee.case)) %>%
  dplyr::select(value) %>%
  distinct() %>%
  transmute(id = value, label = value, infectee.case = value) %>%
  left_join(., other_clusters, by = "infectee.case") %>%
  dplyr::select(id, label, cluster.risk) %>%
  mutate(color = case_when(cluster.risk == '2' ~ '#EEC085',  # RGB(255, 127, 14)
                           cluster.risk == '1' ~ '#69AA80',  # RGB(31, 119, 180)
                           cluster.risk == '3' ~ '#DD5F5D', 
                           TRUE ~ '#606060')) %>%
  left_join(., source_imported, by = "id") %>%
  mutate(color = case_when(pair.type == 'imported' ~ '#427AB2',
                           TRUE ~ color)) %>%
  distinct()

V(network_other)$color <- nodes_other %>% pull(color)
V(network_other)$size <- 5
V(network_other)$frame.color <- "#606060"
V(network_other)$shape <- 'circle'


plot(network_other, 
     edge.arrow.size = .05,
     vertex.label = NA, 
     layout = layout_with_fr)
legend("topright",  # 
       legend = c("Transmission",  # 
                  "  Social",      # 
                  "  Family",
                  "  Work",
                  "",
                  "Source",         # 
                  "  Imported source",
                  "  Local source"), 
       pch = c(NA, 16, 16, 16, NA,NA, 16, 16),
       pt.bg = c(NA,
                 '#69AA80',  # 
                '#EEC085',    # 
                '#DD5F5D', 
                NA,
                NA,
                "#606060",  # 
                "#427AB2"),  #
       col = c(NA,
               '#69AA80',  # 
               '#EEC085',    # 
                '#DD5F5D', 
               NA,
                 NA,
                 "#606060",  # 
                 "#427AB2"),  # 
       
       pt.cex = c(NA, 1.5, 1.5, 1.5, NA,NA, 1.5, 1.5),
      
       bty = "n",  # 
       cex = 0.8,  # 
 
       x.intersp = 1.5, 
       y.intersp = 1)  


