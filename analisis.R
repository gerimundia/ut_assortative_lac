
rm(list=ls())
gc()

pacman::p_load(sampleSelection, dplyr, ggplot2, stargazer)
options(scipen=999)

rutadatos <- "C:/Users/gerim/OneDrive - El Colegio de México A.C/Articulos/UT y AM Argentina/"

load(paste0(rutadatos,"datos/datos.RData"))
names(datos)

datos %>% 
  filter(unida==1) %>% 
  group_by(cohorte) %>% 
  summarise(promedio=mean(tss_grangrupo_tnr, na.rm=T))

modelo <- tss_grangrupo_tnr ~ homogamia + cohorte + as.factor(educacion1) + 
  ocupacion1 + ocupacion2 + tipounion + menores18 + difetaria

modelo0 <- glm(formula = modelo,
               data = datos)

summary(modelo0)

modelo1 <- selection(
  selection = unida ~ cohorte + as.factor(educacion1),
  outcome   = modelo,
  method    = "2step",
  data      = datos
)

summary(modelo1)

# Inverse Mills ratio is statistically different from zero --- selection bias.




