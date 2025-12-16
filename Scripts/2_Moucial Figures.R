
library(tidyverse); library(RColorBrewer); library(patchwork); library(ggregplot); library(MetBrewer)


# set-up ------------------------------------------------------------------

source('Functions/CleanINLA.R')

BehavMList <- readRDS("Output/BehavList.rds")
CondMList <- readRDS("Output/CondList.rds")
ParasiteMList <- readRDS("Output/ParasiteMList.rds")

ParasitePal <- brewer.pal(7, "Reds")[5:7] 
BehavPal <- brewer.pal(7, "Purples")[5:7] 
CondPal <- brewer.pal(8, "Greens")[5:7]

Pals <- list(BehavPal, CondPal, ParasitePal)

PalResponse <- met.brewer("Monet", n=9, "discrete")[c(2,6,8)]
PalResponse <-  met.brewer("Peru1", n=6, "discrete")[c(1,3,6)]
PalSupp <-  met.brewer("Renoir", n=12, "discrete")[3:4]



# overview plots & table  -------------------------------------------------

#ParaColOverview <- nationalparkcolors::park_palette("Arches", n=5)
ParaSumPal <- MetBrewer::met.brewer("Pissaro", 7, "discrete") 
ParaTextPal <- MetBrewer::met.brewer("Lakota", 6, "discrete") 
ParaTextColours <- rep(ParaTextPal[3], 6) %>% c(rep(ParaTextPal[4], 3)) %>% c(rep(ParaTextPal[6], 3))

ParaLongBin <- Spouce %>% 
  filter(Obs_rank==1) %>%
  mutate(Year=as.factor(Year)) %>% 
  dplyr::select(ParasitesBin, "Year") %>%  
  gather(key="Parasite", value="InfStatus", 1:12) %>% 
  filter(!is.na(InfStatus)) %>% 
  mutate(Parasite=str_remove(Parasite, "_inf")) %>% 
  mutate(Parasite=str_remove(Parasite, "_inf")) %>% 
  mutate(Parasite=str_remove(Parasite, "_epg")) %>% 
  mutate(Parasite=str_remove(Parasite, "_n")) %>% 
  mutate(Parasite=str_remove(Parasite, "_ever")) %>% 
  mutate(Parasite=str_remove(Parasite, "_bin")) %>% 
  mutate(Parasite = replace(Parasite, Parasite == "Hpoly", "H. polygyrus"),
         Parasite = replace(Parasite, Parasite == "Eimeria_all", "Eimeria total"),
         Parasite = replace(Parasite, Parasite == "Ehung", "E. hungaryensis"),
         Parasite = replace(Parasite, Parasite == "Eapionoides", "E. apionodes"), # fix spelling 
         Parasite = replace(Parasite, Parasite == "Euptoni", "E. uptoni"),
         Parasite = replace(Parasite, Parasite == "Capillaria", "C. murissylvatici"), 
         Parasite = replace(Parasite, Parasite == "Ticks", "Ticks"),
         Parasite = replace(Parasite, Parasite == "Mites", "Mites"),
         Parasite = replace(Parasite, Parasite == "Fleas_bin", "Fleas"),
         Parasite = replace(Parasite, Parasite == "Bartonella", "Bartonella spp."),
         Parasite = replace(Parasite, Parasite == "Mhv", "Wood mouse herpesvirus"),
         Parasite = replace(Parasite, Parasite == "Tryp", "T. grosi")) 

ParaLongCount <- Spouce %>% 
  filter(Obs_rank==1) %>%
  mutate_at(vars(contains("epg")), ~log(.x + 1)) %>% 
  mutate(Year=as.factor(Year)) %>% 
  dplyr::select(Parasites[1:8], "Year") %>%  
  gather(key="Parasite", value="InfBurden", 1:8) %>% 
  filter(!is.na(InfBurden)) %>% 
  mutate(Parasite = replace(Parasite, Parasite == "Hpoly_epg", "H. polygyrus, log EPG"),
         Parasite = replace(Parasite, Parasite == "Eimeria_all_epg", "Eimeria total, log OPG"),
         Parasite = replace(Parasite, Parasite == "Ehung_epg", "E. hungaryensis, log OPG"),
         Parasite = replace(Parasite, Parasite == "Eapionoides_epg", "E. apionoides, log OPG"),
         Parasite = replace(Parasite, Parasite == "Euptoni_epg", "E. uptoni, log OPG"),
         Parasite = replace(Parasite, Parasite == "Capillaria_epg", "C. murissylvatici, log EPG"), 
         Parasite = replace(Parasite, Parasite == "Ticks_n", "Ticks, n"),
         Parasite = replace(Parasite, Parasite == "Mites_n", "Mites, n")) 

ParaLongCount <- Spouce %>% 
  filter(Obs_rank==1) %>%
  mutate_at(vars(contains("epg")), ~log(.x + 1)) %>% 
  mutate(Year=as.factor(Year)) %>% 
  dplyr::select(Parasites[1:8], "Year") %>% 
  gather(key="Parasite", value="InfBurden", 1:8) %>% 
  filter(!is.na(InfBurden)) %>% 
  mutate(Parasite = replace(Parasite, Parasite == "Hpoly_epg", "H. polygyrus"),
         Parasite = replace(Parasite, Parasite == "Eimeria_all_epg", "Eimeria total"),
         Parasite = replace(Parasite, Parasite == "Ehung_epg", "E. hungaryensis"),
         Parasite = replace(Parasite, Parasite == "Eapionoides_epg", "E. apionodes"),
         Parasite = replace(Parasite, Parasite == "Euptoni_epg", "E. uptoni"),
         Parasite = replace(Parasite, Parasite == "Capillaria_epg", "C. murissylvatici"), 
         Parasite = replace(Parasite, Parasite == "Ticks_n", "Ticks"),
         Parasite = replace(Parasite, Parasite == "Mites_n", "Mites")) 



ParaLongBin2 <- ParaLongBin %>% 
  group_by(Year, Parasite) %>% 
  summarise(PrevMean=round(mean(InfStatus), digits=3), 
            PrevSE=plotrix::std.error(InfStatus) %>% round(., digits=3)) %>% as.data.frame() 

ParaLongCount2 <- ParaLongCount %>% 
  group_by(Year, Parasite) %>% 
  summarise(InfMean=round(mean(InfBurden), digits=3), 
            InfSE=plotrix::std.error(InfBurden) %>% round(., digits=3)) %>% as.data.frame() 

ParaBinAxis <- ParaLongBin2$Parasite[c(8,3:6,2,11,9,7,1,10,12)]

ParaLongBin2 %>% 
  ggplot(aes(x=Year, y=Parasite, fill=PrevMean)) + 
  geom_tile(colour="black") + 
  geom_text(aes(label=PrevMean)) + 
  scale_fill_gradient(low="white", high=ParaSumPal[2], na.value="grey89", name='Mean Prevalence') + 
  theme_classic(base_size = 20) + 
  #scale_y_discrete(limits=rev(ParaLongBin2$Parasite %>% unique)) + 
  scale_y_discrete(limits=rev(ParaBinAxis)) + 
  theme(axis.text.y = element_text(colour = rev(ParaTextColours)),
        legend.position = "top", 
        legend.key.width = unit(1, "null"),
        legend.spacing.x = unit(2.0, 'cm'), 
        legend.text = element_text(size=14),
        legend.title = element_text(size=18)) + 
  guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5)) -> BinMean 

ParaCountAxis <- ParaLongCount2$Parasite[c(6, 2:5, 1, 7:8)] 
ParaCountAxis <- ParaBinAxis

ParaLongCount2 %>% 
  ggplot(aes(x=Year, y=Parasite, fill=InfMean)) + 
  geom_tile(colour="black") + 
  geom_text(aes(label=InfMean)) + 
  scale_fill_gradient(low="white", high=ParaSumPal[6], na.value="grey89", name='Mean Count') + 
  theme_classic(base_size = 20) + 
  scale_y_discrete(limits=rev(ParaBinAxis)) + 
  theme(#axis.text.y = element_text(colour = rev(ParaTextColours[1:8])),
        axis.text.y = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "top", 
        legend.key.width = unit(1, "null"),
        legend.spacing.x = unit(2.0, 'cm'), 
        legend.text = element_text(size=14),
        legend.title = element_text(size=18)) + 
  guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5)) -> CountMean 


(BinMean | CountMean)  + 
  plot_annotation(tag_levels="A") + 
  ggsave('Figures/InfHeatMapCondensed.png', units='mm', height=200, width=250, dpi=400)

# read in model output ----------------------------------------------------

AllYearFiles <- list.files("Output", pattern = "List")

AllYears <- lapply(AllYearFiles, function(x){
  readRDS(paste0("Output/", x))
})

names(AllYears) <- lapply(AllYearFiles, function(x){
  str_split(x, "List") %>% unlist %>% .[1] %>% str_remove(., "M")
}) %>% unlist()

Mods <- c("Behaviour", "Condition", "Parasite")

# tidy outputs ------------------------------------------------------------

AllYearsDF <- lapply(AllYears, function(x){
  lapply(1:length(x), function(i){
    model<-x[[i]]
    clean.INLA(model) 
  }) %>% bind_rows() 
})


AllYearsDF <- lapply(1:length(AllYearsDF), function(x){
  AllYearsDF[[x]] %>% mutate(ModelSet=Mods[x])
})

# axis & other tidy set-up --------------------------------------------------------

PlotNames <- c("Behaviour", "Condition", "Parasite")

df <- bind_rows(AllYearsDF)

df = df %>%
  dplyr::filter(Term != "(Intercept)") %>%
  dplyr::mutate(Term = replace(Term, Term == "Supp_correctedTransbreed", "Diet, Supplemented"),
                Term = replace(Term, Term == "Repro_binY", "Reproductive, Yes"),
                Term = replace(Term, Term == "SexM", "Sex, Male"),
                Term = replace(Term, Term == "TreatedY", "Drug, Treated"),
                Term = replace(Term, Term == "Year2016", "Year, 2016"),
                Term = replace(Term, Term == "Year2017", "Year, 2017"),
                Term = replace(Term, Term == "Smi", "ScaledMassIndex"),
                Term = replace(Term, Term == "AnnualDensity", "Density")) %>% 
  dplyr::mutate(Response = replace(Response, Response == "PopSize2", "NewBirths"),
                Response = replace(Response, Response == "AnnualDensity", "Density"), 
                Response = replace(Response, Response == "Smi", "ScaledMassIndex"),
                Response = replace(Response, Response == "Weight_g", "Weight, g"),
                Response = replace(Response, Response == "Total_fat_score", "TotalFatScore"),
                Response = replace(Response, Response == "Iga_conc", "IgA"),
                Response = replace(Response, Response == "Igg_std", "IgG"), 
                Response = replace(Response, Response == "Albumin_conc", "SerumAlbumin"),
                Response = replace(Response, Response == "Protein_conc", "TotalProtein"), 
                Response = replace(Response, Response == "Hpoly_epg", "H. polygyrus, EPG"),
                Response = replace(Response, Response == "Eimeria_all_epg", "Eimeria total, OPG"),
                Response = replace(Response, Response == "Ehung_epg", "E. hungaryensis, OPG"),
                Response = replace(Response, Response == "Eapionoides_epg", "E. apionodes, OPG"),
                Response = replace(Response, Response == "Euptoni_epg", "E. uptoni, OPG"),
                Response = replace(Response, Response == "Capillaria_epg", "C. murissylvatici, EPG"), 
                Response = replace(Response, Response == "Ticks_n", "Ticks, n"),
                Response = replace(Response, Response == "Mites_n", "Mites, n"),
                Response = replace(Response, Response == "Fleas_bin", "Fleas, Inf"),
                Response = replace(Response, Response == "Bartonella_inf", "Bartonella spp., Inf"),
                Response = replace(Response, Response == "Mhv_ever", "WMHV, Inf"),
                Response = replace(Response, Response == "Tryp_ever", "T. grosi, Inf")
  )


df <- df %>% 
  mutate(Sig3=case_when(Sig=="*" ~TRUE,
                        Sig==""  ~FALSE))

dfs <- lapply(1:length(AllYearsDF), function(x){
  df %>% filter(ModelSet==PlotNames[x]) -> df 
  return(df)
})

dfs_supp <- lapply(dfs, function(x){
  x %>% filter(Term=="Diet, Supplemented") -> df 
  return(df)
})

# save output 

saveRDS(dfs, "Output/ModelResultsClean.rds")

dfs <- readRDS("Output/ModelResultsClean.rds")

lapply(1:length(dfs), function(x){
  write.csv(dfs[[x]], paste0("Tables/", Mods[x], "ResultsClean.csv"))
})

# prep for plots ------ 
AxisLabels <- list()
AxisLabels[[1]] <- dfs_supp[[1]] %>% arrange(Estimate) %>% 
  pull(Response)

AxisLabels[[2]] <- dfs_supp[[2]] %>% arrange(Estimate) %>% 
  pull(Response)

AxisLabels[[3]] <- dfs_supp[[3]] %>% arrange(Estimate) %>% 
  pull(Response)

AxisLabels[[3]] <- c(
  expression(paste(italic("E. uptoni"), "-OPG")), 
  expression(paste(italic("Eimeria"), ' total-OPG')), 
  expression(paste(italic("E. hungaryensis"), "-OPG")),
  "Wood mouse herpesvirus-PI",
  expression(paste(italic("E. apionodes"), "-OPG")), 
  expression(paste(italic("H. polygyrus"), "-EPG")), 
  expression(paste(italic("Ixodes spp."), "-N")), 
  expression(paste(italic("T. grosi"), "-PI")), 
  "Fleas-PI", "Mites-PI", 
  expression(paste(italic("Bartonella spp."), "-PI")), 
  expression(paste(italic("C. murissylvatici"), "-EPG"))
)

AxisBreaks <- list()
AxisBreaks[[1]] <- dfs[[1]] %>% 
  filter(Term=="Diet, Supplemented") %>% 
  arrange(Estimate) %>% 
  pull(Response) 
AxisBreaks[[2]] <- dfs[[2]] %>% 
  filter(Term=="Diet, Supplemented") %>% 
  arrange(Estimate) %>% 
  #filter(!Response %in% c("Smi")) %>% 
  pull(Response)
AxisBreaks[[3]] <- dfs[[3]] %>% 
  filter(Term=="Diet, Supplemented") %>% 
  arrange(Estimate) %>% 
  pull(Response)


# supplement highlight plots ----------------------------------------------
AllYearPlots <- 
  lapply(1:length(dfs_supp), function(x){
    df <- dfs_supp[[x]]
    Starloc <- max(df$Upper) + (max(df$Upper) - min(df$Lower))/10 
    df %>% 
      ggplot(aes(x=reorder(Response, Estimate), y=Estimate)) + 
      geom_errorbar(aes(ymin=Lower, ymax=Upper), width=0.15) + 
      #geom_point(size=3, pch=21, fill=Pals[[x]][2]) + 
      geom_hline(aes(yintercept = 0), lty = 2) + 
      geom_point(size=3, pch=21, fill=PalResponse[x]) + 
      geom_text(aes(label = Sig2, 
                    y = Starloc), show.legend = F) + 
      scale_x_discrete(limits=AxisBreaks[[x]], labels=AxisLabels[[x]]) + 
      theme_bw(base_size=18) + 
      theme(legend.position = "none", 
            axis.text.x = element_text(angle=45, hjust=1))  + 
      ggtitle(PlotNames[x]) + 
      labs(x="Response", y="Effect of Supplementation")
  })

df <- dfs_supp[[3]]
Starloc <- max(df$Upper) + (max(df$Upper) - min(df$Lower))/10 
ParaTextColours2 <- rep(ParaTextPal[3], 3) %>% c(rep(ParaTextPal[6], 1)) %>% 
  c(rep(ParaTextPal[3], 2)) %>% c(rep(ParaTextPal[4], 1)) %>% c(rep(ParaTextPal[6], 1)) %>% 
  c(rep(ParaTextPal[4], 2)) %>% c(rep(ParaTextPal[6], 1)) %>% 
  c(rep(ParaTextPal[3], 1))  
# 3 = GI 
# 4 = ecto 
# 6 = blood 

AllYearPlots[[3]] <- # rewrite with coloured axis labels by parasite groups 
      df %>% ggplot(aes(x=reorder(Response, Estimate), y=Estimate)) + 
      geom_errorbar(aes(ymin=Lower, ymax=Upper), width=0.15) + 
      #geom_point(size=3, pch=21, fill=Pals[[x]][2]) + 
      geom_hline(aes(yintercept = 0), lty = 2) + 
      geom_point(size=3, pch=21, fill=PalResponse[3]) + 
      geom_text(aes(label = Sig2, 
                    y = Starloc), show.legend = F) + 
      scale_x_discrete(limits=AxisBreaks[[3]], labels=AxisLabels[[3]]) + 
      theme_bw(base_size=18) + 
      theme(legend.position = "none", 
            axis.text.x = element_text(angle=45, hjust=1,
                                       colour = ParaTextColours2))  + 
      ggtitle(PlotNames[3]) + 
      labs(x="Response", y="Effect of Supplementation")

(AllYearPlots[[1]] + AllYearPlots[[2]] + AllYearPlots[[3]] & xlab(NULL)) +
  plot_annotation(tag_levels = "A") + 
  plot_layout(widths = c(1, 1.15, 1.3))-> SuppPanel 

SuppPanel + ggsave("Figures/AllYearsPanelFinFinFin.png", units="mm", height=150, width=340, dpi=400)

# all results plot   ---------------------------------------------------------

# ranked predictor order 
rr = df %>%
  dplyr::group_by(Term) %>%
  dplyr::rename("signif"=Sig3) %>%
  dplyr::summarise(
    Sig = n_distinct(Response[signif == TRUE]),
    Pos = n_distinct(Response[ signif == TRUE & Estimate > 0 ]),
    Neg = n_distinct(Response[ signif == TRUE & Estimate < 0 ]),
    Tested = n_distinct(Response),
    prop_tested = Sig / Tested,
    null = Tested - Sig
  ) %>%
  dplyr::arrange(desc(Sig)) %>%
  dplyr::mutate(
    rank = rank(-Sig, ties.method = "min")
  )

rank_drivers =  rr$Term
Term_order = c(rank_drivers)[c(1,4,2:3,5:6,9:10, 7:8)]

df = df %>%
  dplyr::mutate(Term = factor(Term, levels=rev(Term_order), ordered=TRUE))

dfs <- lapply(1:3, function(x){
  df %>% filter(ModelSet==Mods[x])
})

AllYearsSupp <- lapply(dfs, function(x){
  x %>% filter(Term=="Diet, Supplemented") -> df 
  return(df)
})


# full model summary plots ------------------------------------------------
plot_width = 20
csx = MetBrewer::met.brewer("Benedictus")
figures <- lapply(1:3, function(x){
  df <- dfs[[x]] 
  terms <- df$Term %>% unique %>% length 
  df %>% dplyr::filter(!is.na(Estimate)) %>%
    dplyr::filter(ModelSet==Mods[x]) %>% 
    ggplot() +
    #geom_tile(aes(Disease, Term, fill=mean)) + 
    geom_point(aes(Response, Term, fill=Estimate), size=5, pch=21, stroke=0.25) + 
    geom_point(data = df[ df$Sig3 == TRUE & !is.na(df$Sig3), ], 
               aes(Response, Term), col="black", size=5, pch=21, fill=NA, stroke=1) + 
    #scale_fill_gradient2(low=scales::muted(csx[1]), high=scales::muted(csx[length(csx)]), na.value = "grey70", name="Effect on outbreak risk\n(log odds)") + 
    scale_fill_gradient2(low=csx[length(csx)], high=csx[1], 
                         na.value = "grey70", name="Estimate") + 
    theme_classic() + 
    coord_fixed() + 
    geom_hline(yintercept=terms-0.5, linetype="dashed") + 
    theme(axis.text.x = element_text(size=12, angle=90, vjust=0.4), 
          #axis.text.x = element_blank(), 
          axis.text.y = element_text(size=12), 
          #axis.title = element_text(size=14),
          axis.title = element_blank(),
          strip.text = element_text(size=14.5),
          panel.grid.major.x = element_line(size=0.2, color="grey78"),
          strip.background = element_blank()) + 
    scale_x_discrete(position="bottom", 
                     limits=AxisBreaks[[x]], labels=AxisLabels[[x]]) + 
    scale_y_discrete() +
    theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1)) + 
    theme(legend.position="top", 
          legend.text = element_text(size = 10),
          legend.title = element_text(size = 9), 
          legend.key.size = unit(0.85, "lines")) + 
    xlab("Response") + ylab("Predictor") 
}) 

ggsave(figures[[1]], file="Figures/ModelSummaryBehaviourFin.png", 
       device="png", units="in", dpi=600, width=5, height=4, scale=0.95)

ggsave(figures[[2]], file="Figures/ModelSummaryConditionFin.png", 
       device="png", units="in", dpi=600, width=6, height=4, scale=0.95)

ggsave(figures[[3]], file="Figures/ModelSummaryParasitesFin.png", 
       device="png", units="in", dpi=600, width=8.5, height=4.5, scale=0.95)

require(patchwork) 

(figures[[1]] | figures[[2]] | figures[[3]] ) + 
  plot_annotation(tag_levels = "A") + 
  #plot_layout(widths = c(1, 0.9, 1))
  ggsave("Figures/ModelSummaryFullFin.png", 
         units="mm", height=150, width=380, dpi=400)
