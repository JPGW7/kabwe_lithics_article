##### SETUP #####

#### Working directory ####
setwd("") #whatever working directory is preferred

if(!require(readxl)){install.packages("readxl")}
if(!require(tidyverse)){install.packages("tidyverse")}
if(!require(ggpubr)){install.packages("ggpubr")}
if(!require(stringr)){install.packages("stringr")}

#### Graphical parameters ####
theme_set(theme_bw())
theme_update(panel.grid.major.x = element_blank(), panel.grid.major.y = element_blank(),
             panel.grid.minor.y = element_blank(), panel.border = element_rect(colour = "black", fill = NA),
             axis.text = element_text(size = 8, colour = "black"), legend.text = element_text(size = 8),
             legend.title = element_text(size = 8), axis.title.y = element_text(size = 8),
             legend.key.size = unit(5, "mm"), legend.key.spacing = unit(4, "pt"))
options(ggplot2.discrete.fill = RColorBrewer::brewer.pal(12, "Set3"),
        ggplot2.discrete.colour = RColorBrewer::brewer.pal(12, "Set3"))
label_fix <- scale_x_discrete(labels=function(x) sub("-","-\n",x,fixed=TRUE))

#### Base data ####
data <- read_excel("online_resource_5_raw_data.xlsx") 
#set this to whatever path online_resource_5_raw_data.xlsx is stored at
data <- data %>% 
  mutate(Abrasion = case_match(Abrasion,c("Light", "Moderate", "Rolled") ~ "Abraded",
                               .default = Abrasion),
         `Weathering/staining` = case_match(`Weathering/staining`,
                                            c("Red staining, tertiary") ~ "Red staining",
                                            c("White staining, primary", "White staining, secondary",
                                              "White staining, tertiary") ~ "White staining",
                                            c("Yellow and red staining, secondary") ~ "Yellow/red staining",
                                            c("Yellow staining, secondary", "Yellow staining, tertiary") ~ "Yellow staining",
                                            .default= `Weathering/staining`),
         Breakage = case_match(
           Breakage,
           c("Distal", "Lateral", "Medial", "Notch", "Proximal") ~ "Broken",
           .default = Breakage),
         RawMat = fct_other(RawMat, drop = c("Chert, brown",
                                             "Chert, potlitted",
                                             "Chert, grey"),
                            other_level = "Cherts"),
         RawMat = if_else(RawMat == "Shale, baked",
                          true = "Shale",
                          false = RawMat),
         RawMat = if_else(RawMat == "Arkose/sandstone/quartzite",
                          true = "Arkose",
                          false = RawMat),
         Type = if_else(Type == "Retouched flake",
                        true = "Edge-modified flake",
                        false = Type),
         Cortex = factor(Cortex,
                         levels = c("Primary",
                                    "Secondary",
                                    "Tertiary")),
         RetPlan = if_else(RetPlan == "Nose",
                           true = "Nosed",
                           false = RetPlan),
         EdgeType = if_else(EdgeType == "Bifacial retouch",
                            true = "Bifacial",
                            false = EdgeType),
         PlatType = if_else(PlatType == "Simple",
                            true = "Flat",
                            false = PlatType),
         CoreType = if_else(CoreType == "Hierachical",
                            true = "Hierarchical",
                            false = CoreType),
         AreaArtComp = Length * Width,
         Elon = Length / Width,
         Thin = Thick / Width,
         SDI = ScarC / AreaArtComp * 645.16)

#### Composition data ####
comp_data <- data %>% mutate(Sediments = replace_na(Sediments, "Unknown"),
                             Sediments = factor(Sediments, levels =
                                                  c("Yellow clay",
                                                    "Dark clay",
                                                    "Unknown layer")))

##### FIGURES #####
### run this to save figures and change accordingly ###
ggsave("fig_name",
       path = "",
       width = 174, height = 125, dpi = 600, units = "mm", bg = "white")

#### Fig. 4 - count of flake types from Kabwe ####

p_flakecats <- comp_data %>% select(NMDS_type, Sediments, Type) %>% 
  mutate(NMDS_type = if_else(NMDS_type == "Flake, edgedamaged",
                             true = "Flake",
                             false = NMDS_type),
         NMDS_type = if_else(NMDS_type == "Blade fragment",
                             true = "Blade",
                             false = NMDS_type),
         NMDS_type = if_else(NMDS_type == "Core maintenance flake",
                             true = "Core maintenan-\nance flake",
                             false = NMDS_type),
         NMDS_type = if_else(NMDS_type == "Bec",
                             true = "Perforator",
                             false = NMDS_type)) %>% 
  group_by(Sediments, NMDS_type) %>% 
  filter(Type == "Flake" |
           Type == "Edge-modified flake" |
           Type == "Broken flake") %>% 
  ggplot(aes(x = Sediments, fill = fct_infreq(str_wrap(NMDS_type, width = 15)))) +
  geom_bar(position = position_dodge2(width = 0.2, preserve = "single")) +
  labs(y = "Count",
       x = "",
       fill = "Flake categories") +
  scale_y_continuous(breaks = seq(0, 25, by = 3)) +
  theme(legend.position = "inside",
        legend.justification = c(0.95, 0.95),
        legend.title.position = "top",
        legend.key.height = unit(5, "mm"),
        legend.key.width = unit(5, "mm"), 
  )

##### Figure 8 - Diacritical ordering of removals on hierarchical cores #####
if(!require(DiagrammeR)){install.packages("DiagrammeR")}

#### Reduction sequence data ####
e705_nodes <-
  read_excel("online_resource_6_diactical_data.xlsx", sheet = 1)
e705_edges <-
  read_excel("online_resource_6_diactical_data.xlsx", sheet = 2)
e908_nodes <- 
  read_excel("online_resource_6_diactical_data.xlsx", sheet = 3)
e908_edges <-
  read_excel("online_resource_6_diactical_data.xlsx", sheet = 4)

#### Fig. 8 ####
e705_matrix <-
  create_graph(graph_name = "E705 Reduction Sequence",
               attr_theme = "tb") %>% 
  add_nodes_from_table(
    table = e705_nodes,
    label_col = label) %>% 
  add_edges_from_table(
    table = e705_edges,
    from_col = from,
    to_col = to,
    from_to_map = label) %>% 
  drop_node_attrs(node_attr = id_external) %>% 
  add_global_graph_attrs(
    attr = c("style", "shape", "color", "color"),
    value = c("solid", "square", "black", "black"),
    attr_type = c("edge", "node", "edge", "node"))
e908_matrix <-
  create_graph(graph_name = "E908 Reduction Sequence",
               attr_theme = "tb") %>% 
  add_nodes_from_table(
    table = e908_nodes,
    label_col = label) %>% 
  add_edges_from_table(
    table = e908_edges,
    from_col = from,
    to_col = to,
    from_to_map = label) %>% 
  drop_node_attrs(node_attr = id_external) %>% 
  add_global_graph_attrs(
    attr = c("style", "shape", "color", "color"),
    value = c("solid", "square", "black", "black"),
    attr_type = c("edge", "node", "node", "edge"))

p_reduction <- combine_graphs(e705_matrix, e908_matrix)
export_graph(p_reduction, "", 
             file_type = "svg") # This figure is coloured and edited manually in Inkscape

##### TABLES #####

#### Table S3 ####

#### Cores ####
data %>% 
  filter(Type == "Core" | Type == "Core-on-flake") %>%  
  select(Length, Width, Thick, Area, Elon, Thin) %>% 
  map_df(.f = ~broom::tidy(summary(.x)), .id = "Variable")%>% 
  as.data.frame() %>% 
  mutate_if(is.numeric, round, digits = 2)
#### Umodified flakes ####
data %>% 
  filter(Type == "Flake" | Type == "Broken flake",
         EdgeType == "Unmodified",
         Breakage == "Complete") %>% 
  select(Length, Width, Thick, Area, Elon, Thin, SDI) %>% 
  map_df(.f = ~broom::tidy(summary(.x)), .id = "Variable")%>% 
  as.data.frame() %>% 
  mutate_if(is.numeric, round, digits = 2)
#### Modified flakes ####
data %>% 
  filter(Type == "Flake" | Type == "Broken flake" | Type == "Edge-modified flake") %>% 
  mutate(Type = replace_na(RetType, "Unmodified flake")) %>% 
  mutate(Type = if_else(Type == "Unmodified flake",
                        true = Type,
                        false = "Modified flake")) %>% 
  filter(EdgeType != "Unmodified", Breakage == "Complete", Type == "Modified flake") %>% 
  select(Length, Width, Thick, Area, Elon, Thin, SDI) %>% 
  map_df(.f = ~broom::tidy(summary(.x)), .id = "Variable") %>% 
  as.data.frame() %>% 
  mutate_if(is.numeric, round, digits = 2)

#### TESTS FOR DIFFERENCES ACROSS LAYERS ####

t_plattypes <- comp_data %>% 
  select(PlatType, Sediments) %>% 
  na.omit() %>% 
  group_by(Sediments, PlatType) %>% 
  summarise(PlatTypeN = n()) %>% 
  spread(Sediments, PlatTypeN) %>% 
  as.data.frame() %>% 
  replace(is.na(.), 0)
#some cells contain 0, so we apply the Haldane-Anscombe correction by adding 0.5 to all cells
t_plattypes$`Yellow clay` <- t_plattypes$`Yellow clay` + 0.5
t_plattypes$`Dark clay` <- t_plattypes$`Dark clay` + 0.5
fisher.test(t_plattypes[-1], hybrid = TRUE)

t_scarpat <- comp_data %>% 
  select(ScarPat, Sediments) %>% 
  na.omit() %>% 
  group_by(Sediments, ScarPat) %>% 
  summarise(ScarPatN = n()) %>% 
  spread(Sediments, ScarPatN) %>% 
  as.data.frame() %>% 
  replace(is.na(.), 0)
fisher.test(t_scarpat[-1], hybrid = TRUE)

t_retouch <- comp_data %>% 
  select(RetType, Sediments) %>% 
  na.omit() %>% 
  group_by(Sediments, RetType) %>% 
  summarise(RetTypeN = n()) %>% 
  spread(Sediments, RetTypeN) %>% 
  as.data.frame() %>% 
  replace(is.na(.), 0) 
#some cells contain 0, so we apply the Haldane-Anscombe correction by adding 0.5 to all cells
t_retouch$`Yellow clay` <- t_retouch$`Yellow clay` + 0.5
t_retouch$`Dark clay` <- t_retouch$`Dark clay` + 0.5
fisher.test(t_retouch[-1])