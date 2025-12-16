
# 1_Moucial Models INLA_3yrs.R ####

{
  
  library(cowplot); library(INLA); library(ggregplot); library(tidyverse); 
  library(fs); library(MCMCglmm); library(magrittr)
  library(patchwork)
  
  Spouce <- read_csv("Data/SpouceMovementFin.csv")  #882 
  
  Spouce %<>% mutate_at(c("X", "Y"), ~.x/10)
  
  #dir_create("Output")
  
  theme_set(theme_cowplot())
  
}

#BehavMList <- readRDS("Output/BehavList.rds")
#CondMList <- readRDS("Output/CondList.rds")
#ParasiteMList <- readRDS("Output/ParasiteMList.rds")

# Behavior Models  ---------------------------------------------------------------

# 1. Do supplemented individuals have higher degree/ betweenness 
# 2. Do supplemented grids have higher density and 
# 3. Is movement / space use changed by nutrition

Behavs <- Spouce %>% dplyr::select(LifetimeDensity:Strength,
                                   # MCPArea,
                                   MaxDistance:SumMovement) %>% names %>%
  setdiff("MinDistance") %>% 
  setdiff("MinMovement") %>% 
  setdiff("LifetimeDensity") %>% 
  setdiff("Degree") %>% 
  setdiff("MeanDistance") %>% 
  setdiff("MaxMovement") %>% 
  setdiff("MeanMovement") 

FamilyList <- c("gaussian", "poisson", 
                rep("gaussian", 2))

names(FamilyList) <- Behavs

Covar <- c("Sex", "Supp_corrected", "Repro_bin", "Treated", "Year")  # repro 

r <- 1

BehavMList <- list()

for(r in r:length(Behavs)){
  
  require(INLA)
  require(magrittr)  
  
  print(Behavs[r])
  
  Spouce %>% dplyr::select(all_of(Covar), 
                           X, Y, 
                           Behavs[r], Pittag) %>% 
    mutate_at("Year", as.factor) %>% 
    mutate_at(vars(matches("Distance|Movement")), ~log(.x + 1)) %>% 
    # mutate_at(vars(matches("Distance|Movement|MCPArea")), ~kader:::cuberoot(.x)) %>% 
    na.omit %>% unique -> TestDF
  
  TestDF %>% nrow %>% print
  
  M1 <- INLAModelAdd(
    
    Data = TestDF, Beep = F,
    Response = Behavs[r],
    Explanatory = Covar,
    Family = FamilyList[[Behavs[r]]],
    Random = "Pittag", RandomModel = "iid",
    # Add = "f(Pittag, model = 'iid')",
    AddSpatial = F
    
  )
  
  BehavMList[[Behavs[r]]] <- M1
  
}

BehavMList %>% map("FinalModel") %>% 
  Efxplot(ModelNames = Behavs, 
          VarOrder = c("Supp_correctedTransbreed", "TreatedY"),
          Intercept = F,PointOutline = T) + 
  scale_colour_brewer(palette = "Spectral")

BehavMList %>% saveRDS("Output/BehavList.rds")

# Condition  ---------------------------------------------------------------

# 1. Does supplementation increase host condition (weight, scaled mass index, weight / length residuals, fat scores)?
# 2. Do supplemented individuals have higher antibody responses? 
# 3. Do supplemented individuals have higher circulating protein levels? 

Spouce %<>% mutate_at("Total_fat_score", round) 

Conditions <- Spouce %>% dplyr::select(Smi, #Condition, - condition is pretty correlated with SMI don't need both 
                                       Weight_g, Total_fat_score, 
                                       Iga_conc, Igg_std,
                                       Albumin_conc, Protein_conc) %>% names

FamilyList <- c(rep("gaussian", 3), rep("nbinomial", 1), rep("gaussian", 4))
names(FamilyList) <- Conditions

Covar <- c("Sex", "Supp_corrected", "Treated", "Year")  

r <- 1

CondMList <- list()

for(r in r:length(Conditions[1:5])){
  
  require(INLA)
  require(magrittr)  
  
  print(Conditions[r])
  
  Spouce %>% dplyr::select(all_of(Covar), Conditions[r], Pittag) %>% 
    mutate_at("Year", as.factor) %>% 
    mutate_at(vars(contains("std")), ~log(.x + 1)) %>% 
    mutate_at(vars(matches("Distance|Movement")), ~log(.x + 1)) %>% 
    # mutate_at(vars(contains("Movement")), ~log(.x + 1)) %>% 
    # mutate_at(vars(contains(c("conc", "Smi", "Condition", "Weight_g"))), ~.x %>% scale %>% c) %>% 
    na.omit -> TestDF
  
  TestDF %>% nrow %>% print
  
  f1 <- as.formula(paste(Conditions[r], "~", paste(c(Covar), collapse=" + ")))
  
  M1 <- INLAModelAdd(
    
    Data = TestDF, Beep = F,
    Response = Conditions[r],
    Explanatory = Covar,
    Family = FamilyList[[Conditions[r]]],
    Random = "Pittag", RandomModel = "iid"
    
  )
  
  CondMList[[Conditions[r]]] <- M1
  
}

r <- 6

for(r in r:length(Conditions)){
  
  require(MCMCglmm)
  require(magrittr)  
  
  print(Conditions[r])
  
  Spouce %>% dplyr::select(all_of(Covar), Conditions[r], Pittag) %>% 
    mutate_at("Year", as.factor) %>% 
    mutate_at(vars(contains("std")), ~log(.x + 1) %>% scale %>% c) %>% 
    mutate_at(vars(contains(c("conc", "Smi", "Condition", "Weight_g"))), ~.x %>% scale %>% c) %>% 
    na.omit -> TestDF
  
  TestDF %>% nrow %>% print
  
  M1 <- INLAModelAdd(
    
    Data = TestDF,  Beep = F,
    Response = Conditions[r],
    Explanatory = Covar,
    Family = FamilyList[[Conditions[r]]],
    #Random = "Pittag", RandomModel = "iid"
  )
  
  CondMList[[Conditions[r]]] <- M1
  
}

CondMList %>% map("FinalModel") %>% 
  Efxplot(#ModelNames = Demos, 
          Intercept = F,PointOutline = T) + 
  scale_colour_brewer(palette = "Spectral") + 
  scale_x_discrete(limits="Supp_correctedTransbreed") + 
  scale_y_continuous(limits=c(-2,2))


CondMList %>% saveRDS("Output/CondList.rds")

# Demography / Behaviour part 2 ---------------------------------------------------------------

# 1. Do supplemented grids have higher reproductive activity (new pop growth) - add to behavior set 
# originally included survival (obs length) but unsuitable due to destructive sampling 

Demo <- 
  read.csv("Data/SpouceDemoDF.csv") %>% 
  #filter(!Year == "2017") %>% 
  mutate(PopSize2Scale = log(PopSize2+1)) %>% 
  mutate(Year = as.factor(Year)) %>% 
  mutate(Supp_corrected=case_when(Supplement == "Control" ~ "Conrtol",
                                  Supplement == "Supplemented" ~ "Transbreed"))

# Surv <- Spouce %>%
#   group_by(Pittag, Year) %>% 
#   mutate(ObsLength=max(Jandate)-min(Jandate) + 1,
#          FirstCap=min(Jandate)) %>% ungroup %>% 
#   filter(Obs_rank==1)

#DemoMList <- list()

Demos <-"NewBirths"

#CovarDemo <- c("FirstCap", "Supp_corrected", "Treated", "Year", "Sex")  
CovarRepro <- c("Supp_corrected", "Year", "Week")

# TestDF <- Surv %>% 
#   dplyr::select(ObsLength, CovarDemo) %>% 
#   na.omit() %>% 
#   filter(ObsLength >1) %>% 
#   mutate(Year=as.factor(Year)) 

# DemoMList[[1]] <- INLAModelAdd(
#   
#   Data = TestDF %>% mutate(sqrtObsLength=sqrt(ObsLength)), 
#   Response = "sqrtObsLength",
#   Explanatory = CovarDemo,
#   Family = "gaussian",
#   #Random = "Pittag", RandomModel = "iid"
# )

BehavMList[[5]] <- INLAModelAdd( # append to the other behavs 
  
  Data = Demo,
  Response = "PopSize2",
  Explanatory = CovarRepro,
  Family = "nbinomial",
  #Random = "Pittag", RandomModel = "iid"
)

summary(BehavMList[[5]]$FinalModel)

BehavMList %>% map("FinalModel") %>% 
  Efxplot(ModelNames = c(Behavs,Demos), Intercept = F,PointOutline = T) + 
  scale_colour_brewer(palette = "Spectral") + 
  #scale_x_discrete(limits="Supp_correctedTransbreed") + 
  scale_y_continuous(limits=c(-2,2))

names(BehavMList) <- c(Behavs, Demos)

BehavMList %>% saveRDS("Output/BehavList.rds")

# Adding behaviour to infection models ####

Behavs <- Spouce %>% dplyr::select(LifetimeDensity:Strength, 
                                   # MCPArea,
                                   MaxDistance:SumMovement) %>% names %>% 
  setdiff("MinDistance") %>% 
  setdiff("MinMovement") %>% 
  setdiff("LifetimeDensity") %>% 
  setdiff("Degree") %>% 
  setdiff("MeanDistance") %>% 
  setdiff("MaxMovement") %>% 
  setdiff("MeanMovement") 

Covar <- c("Sex", "Supp_corrected", "Repro_bin", "Smi", "Treated", "Year")  

Spouce %>% 
  dplyr::select(Hpoly_epg:Fleas_bin) %>% 
  dplyr::select(-Hymenolepid_epg) %>% 
  names %>% 
  c("Bartonella_inf", "Mhv_ever", "Tryp_ever") ->  # or use mhv / tryp ever 
  
  Parasites 

Spouce %<>%
  mutate_at(vars(Parasites), 
            .funs =list(inf= ~case_when(
              . > 0 ~ 1,
              . == 0 ~ 0)))


Spouce %>% dplyr::select(Hpoly_epg_inf:Tryp_ever_inf) %>% names -> 
  ParasitesBin

#Parasites[2:6] <- ParasitesBin[2:6] #use binomial for eimeria & cap bc they are so wonky and overdispersed 

#FamilyList <- rep("nbinomial", 1) %>% c(rep("binomial", 5)) %>%  
# c(rep("nbinomial", 2)) %>% c(rep("binomial", 3))
FamilyList <- rep("nbinomial", 8) %>% c(rep("binomial", 4))
FamilyListBin <- rep("categorical", 12) 

names(FamilyList) <- Parasites
names(FamilyListBin) <- Parasites

RandomList <- rep("Pittag", 10) %>% c(NULL, NULL)
names(RandomList) <- Parasites[1:10]

ClashList <- # sorry Greg can you edit this I don't trust myself to update it with new behav list 
  list(Behavs[1:2], 
       Behavs[1:2+2], 
       Behavs[1:3+4] %>% 
         c(Behavs[1:3+7]) %>% na.omit)

ParasiteMList <- list()

r <- 1

for(r in r:length(Parasites[1:8])){
  
  print(Parasites[r])
  
  Spouce %>% 
    #filter(!Year == 2017) %>% 
    dplyr::select(all_of(Covar), 
                  X, Y,
                  all_of(Behavs), Pittag, Parasites[r]) %>% 
    mutate_at("Year", as.factor) %>% 
    mutate_at(c("X", "Y"), ~.x/10) %>% 
    mutate_at(vars(matches("Distance|Movement")), ~log(.x + 1)) %>% 
    # mutate_at(vars(contains("Movement")), ~log(.x + 1)) %>% 
    # mutate_at(vars(contains("Distance")), ~log(.x + 1) %>% scale %>% c) %>% 
    # mutate_at(vars(contains("Movement")), ~log(.x + 1) %>% scale %>% c) %>% 
    # mutate_at(vars(contains("Density")), ~.x %>% scale %>% c) %>% 
    # mutate_at(vars(contains(c("Condition", "Smi"))), ~.x %>% scale %>% c) %>% 
    na.omit %>% droplevels -> TestDF
  
  TestDF %<>% mutate_at(vars(matches("epg|_n$")), round)
  
  TestDF %>% nrow %>% print
  
  M1 <- INLAModelAdd(
    
    Data = TestDF, 
    Response = Parasites[r],
    Explanatory = c(Covar), 
    Beep = F,
    Family = FamilyList[[Parasites[r]]],
    # Add = c(#"Supp_corrected:Year",
    #   "f(Pittag, model = 'iid')", Behavs)
    Add = Behavs,
    AllModels = T,
    Clashes = ClashList,
    # AddSpatial = T #Coordinates = c("E", "N"),
    Random = "Pittag", RandomModel = "iid"
    
  )
  
  ParasiteMList[[Parasites[r]]] <- M1
  
}

r <- 9

for(r in r:length(Parasites)){
  
  print(Parasites[r])
  
  Spouce %>% 
    #filter(!Year == 2017) %>% 
    #filter(Obs_rank==1) %>% 
    dplyr::select(all_of(Covar), 
                  X, Y, all_of(Behavs),
                  Pittag, Parasites[r]) %>% 
    mutate_at("Year", as.factor) %>% 
    mutate_at(c("X", "Y"), ~.x/10) %>% 
    mutate_at(c("X", "Y"), ~.x/10) %>% 
    mutate_at(vars(contains("Distance")), ~log(.x + 1)) %>% 
    mutate_at(vars(contains("Movement")), ~log(.x + 1)) %>% 
    # mutate_at(vars(contains("Distance")), ~log(.x + 1) %>% scale %>% c) %>% 
    # mutate_at(vars(contains("Movement")), ~log(.x + 1) %>% scale %>% c) %>% 
    # mutate_at(vars(contains("Density")), ~.x %>% scale %>% c) %>% 
    # mutate_at(vars(contains(c("Condition", "Smi"))), ~.x %>% scale %>% c) %>% 
    na.omit %>% droplevels -> TestDF
  
  TestDF %<>% mutate_at(vars(matches("epg|_n$")), round)
  
  TestDF %>% nrow %>% print
  
  if(r < 11){
    
    M1 <- INLAModelAdd(
      
      Data = TestDF, 
      Beep = F,
      Response = Parasites[r],
      Explanatory = Covar,
      Family = FamilyList[[Parasites[r]]],
      # Add = c(#"Supp_corrected:Year",
      #   "f(Pittag, model = 'iid')", Behavs)
      Add = Behavs,
      AllModels = T,
      Clashes = ClashList,
      Random = RandomList[[r]], RandomModel = "iid"
      # AddSpatial = T
      
    )
    
  }else{
    
    M1 <- INLAModelAdd(
      
      Data = TestDF, 
      Beep = F,
      Response = Parasites[r],
      Explanatory = Covar,
      Family = FamilyList[[Parasites[r]]],
      # Add = c(#"Supp_corrected:Year",
      #   "f(Pittag, model = 'iid')", Behavs)
      Add = Behavs,
      AllModels = T,
      Clashes = ClashList
      # Random = RandomList[[r]], RandomModel = "iid"
      # AddSpatial = T
      
    )
    
  }
  
  ParasiteMList[[Parasites[r]]] <- M1
  
}

ParasiteMList %>% saveRDS("Output/ParasiteMList.rds")

ParasiteMList %>% map("AllModels") %>% map(1) %>% 
  Efxplot(#ModelNames = Parasites, 
    # VarOrder = c("Supp_correctedTransbreed", "TreatedY", Behavs),
    Intercept = F, PointOutline = T)

ParasiteMList %>% map("FinalModel") %>% 
  Efxplot(#ModelNames = Parasites, 
    VarOrder = c("Supp_correctedTransbreed", "TreatedY", Behavs),
    Intercept = F, PointOutline = T)

PlotList <- 
  ParasiteMList %>% map("AllModels") %>% 
  map(2) %>% map(~Efxplot(.x, VarOrder = c("Supp_correctedTransbreed", 
                                           "TreatedY",
                                           Behavs)))

PlotList %>% 
  ArrangeCowplot() + plot_layout(guides = "collect")

# Summarising ####

(Supp_Behaviour <- 
   BehavMList %>% 
   map("FinalModel") %>% 
   map("summary.fixed") %>% 
   map(c(data.frame, rownames_to_column)) %>% 
   bind_rows(.id = "To") %>% 
   filter(rowname == "Supp_correctedTransbreed") %>% 
   rename(Lower = `X0.025quant`,
          Upper = `X0.975quant`) %>% 
   mutate(Significant = as.numeric(Lower*Upper>0)) %>% 
   rename(From = rowname))

(Supp_Parasite <-
    ParasiteMList %>% 
    map("FinalModel") %>% 
    map("summary.fixed")  %>% 
    map(c(data.frame, rownames_to_column)) %>% 
    bind_rows(.id = "To") %>% 
    filter(rowname == "Supp_correctedTransbreed") %>% 
    rename(Lower = `X0.025quant`,
           Upper = `X0.975quant`) %>% 
    mutate(Significant = as.numeric(Lower*Upper>0)) %>% 
    rename(From = rowname))

(Behav_Parasite <- 
    ParasiteMList %>% 
    map("FinalModel") %>% 
    map("summary.fixed")  %>% 
    map(c(data.frame, rownames_to_column)) %>% 
    bind_rows(.id = "To") %>% 
    filter(rowname %in% Behavs) %>% 
    rename(Lower = `X0.025quant`,
           Upper = `X0.975quant`) %>% 
    mutate(Significant = as.numeric(Lower*Upper>0)) %>% 
    rename(From = rowname))

FullRelationships <- 
  list(Supp_Behaviour %>% mutate(ResponseType = "Behaviour"),
       Supp_Parasite %>% mutate(ResponseType = "Parasite"), 
       Behav_Parasite %>% mutate(ResponseType = "Parasite")) %>% 
  bind_rows()

library(tidygraph); library(igraph)

NodeLocations <- 
  data.frame(
    
    X = c(0, rep(0.5, nrow(Supp_Behaviour)), rep(1, 12)),
    Y = c(0.5, 
          seq(from = 0, to = 1, length.out = nrow(Supp_Behaviour)), 
          seq(from = 0, to = 1, length.out = 12))
    
  ) %>% as.matrix

library(ggraph)

FullRelationships %>% 
  dplyr::select(From, To, Weight = mean, Significant) %>% 
  graph_from_data_frame %>% 
  as_tbl_graph() %>% #activate(nodes) %>% data.frame %>% 
  ggraph(NodeLocations) + 
  geom_edge_link(aes(colour = Weight, lty = as.factor(Significant))) +
  geom_node_point() +
  geom_node_label(aes(label = name)) +
  scale_edge_colour_gradient2(low = "red", mid = "white", high = "blue") +
  scale_edge_linetype_manual(values = c(2, 1))


