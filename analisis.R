
rm(list=ls())
gc()

pacman::p_load(sampleSelection, dplyr, ggplot2, stargazer, 
               questionr, survey)
options(scipen=999)

rutadatos <- "C:/Users/gerim/OneDrive - El Colegio de México A.C/Articulos/UT y AM Argentina/"

load(paste0(rutadatos,"datos/datos.RData"))
names(datos)

datos$homogamy <- factor(datos$homogamia, 
                         labels=c("Homogamy","Hypogamy","Hypergamy"))

datos %>% 
  filter(unida==1) %>% 
  group_by(homogamia) %>% 
  summarise(promedio=mean(tss_grangrupo_tnr, na.rm=T))

datos %>% 
  filter(unida==1) %>% 
  group_by(cohorte) %>% 
  summarise(promedio=wtd.mean(tss_grangrupo_tnr, 
                              weights = wper,
                              na.rm=T))


# Descriptives -----
wtd.mean(datos$tss_grangrupo_tnr,weights=datos$wper)

table(datos$unida)

datos %>% 
  group_by(unida) %>% 
  summarise(tnr=wtd.mean(tss_grangrupo_tnr,weights=wper))

table(datos$cohorte)
round((100*prop.table(wtd.table(datos$cohorte, datos$unida, 
                                weights=datos$wper), 
                      margin=2)),1)

table(datos$educacion1)
round((100*prop.table(wtd.table(datos$educacion1, datos$unida,
                                weights=datos$wper), 
                      margin=2)),1)

table(datos$homogamia[datos$unida==1])
round((100*prop.table(wtd.table(datos$homogamia[datos$unida==1],
                                weights=datos$wper[datos$unida==1]))),1)

table(datos$ocupacion1[datos$unida==1])
round((100*prop.table(wtd.table(datos$ocupacion1[datos$unida==1],
                                weights=datos$wper[datos$unida==1]))),1)

table(datos$ocupacion2[datos$unida==1])
round((100*prop.table(wtd.table(datos$ocupacion2[datos$unida==1],
                                weights=datos$wper[datos$unida==1]))),1)

table(datos$tipounion[datos$unida==1])
round((100*prop.table(wtd.table(datos$tipounion[datos$unida==1],
                                weights=datos$wper[datos$unida==1]))),1)

table(datos$menores18[datos$unida==1])
round((100*prop.table(wtd.table(datos$menores18[datos$unida==1],
                                weights=datos$wper[datos$unida==1]))),1)

datos %>% 
  filter(unida==1) %>% 
  summarise(spousalagegap=wtd.mean(difetaria, weights=wper))


# Modelo sin seleccion -----
modelo <- tss_grangrupo_tnr ~ homogamia + cohorte + as.factor(educacion1) + 
  ocupacion1 + ocupacion2 + tipounion + menores18 + difetaria

modelo0 <- glm(formula = modelo, 
               weights = datos$wper,
               data = datos)

summary(modelo0)


# Modelo con seleccion -----

# modelo1 <- selection(
#   selection = unida ~ cohorte + as.factor(educacion1),
#   outcome   = modelo,
#   method    = "2step", 
#   weights = datos$wper,
#   data      = datos
#   )

# Not weighted: 
# Inverse Mills ratio is statistically different from zero --- selection bias.

# La funcion selection no soporta pesos. 

# Modelo de seleccion manual. 
datos$unida <- as.integer(datos$unida)

svy_design <- svydesign(
  weights = ~wper, 
  ids = ~1,
  data = datos
)

modelo_seleccion <- svyglm(
  unida ~ cohorte + as.factor(educacion1),
  design = svy_design,
  family = binomial(link = "probit")
)

summary(modelo_seleccion)

# Inverse Mills ratio
datos$xb <- predict(modelo_seleccion, type = "link")
datos$mills <- dnorm(datos$xb) / pnorm(datos$xb)

datos_unidas <- subset(datos, unida == 1)

svy_design_unidas <- svydesign(
  id = ~1,
  weights = ~wper,
  data = datos_unidas)

modelo1 <- svyglm(
  tss_grangrupo_tnr ~ homogamia + cohorte + as.factor(educacion1) + 
  ocupacion1 + ocupacion2 + tipounion + menores18 + difetaria + mills,
  design = svy_design_unidas
)

# Inverse Mills ratio is not statistically different from zero --- not selection bias.

summary(modelo1)



# Graficos----
datos %>% 
  filter(unida==1) %>% 
  group_by(homogamia) %>% 
  summarise(promedio=wtd.mean(tss_grangrupo_tnr, na.rm=T, 
                              weights = wper))

modelo0 <- lm(formula = tss_grangrupo_tnr ~ homogamy, 
               weights = wper,
               data = datos[datos$unida==1, ])

summary(modelo0)

anova(modelo0)

medias <- emmeans::emmeans(modelo0, ~homogamy)
pairs(medias, adjust = "tukey")

# Aunque el ANOVA general pudo haber mostrado diferencias significativas, 
# las comparaciones post-hoc revelan que ninguna comparación por pares 
# es estadísticamente significativa a un nivel de confianza del 95%.

pred <- predict(modelo0, 
                newdata = data.frame(homogamy = 
                          unique(datos[datos$unida==1, ]$homogamy)),
                se.fit = TRUE)

pred_df <- data.frame(
  homogamia = unique(datos[datos$unida==1, ]$homogamy),
  fit = pred$fit,
  se = pred$se.fit
) %>%
  mutate(
    ci_low = fit - 1.96 * se,
    ci_high = fit + 1.96 * se
  )

pred_df

ggplot(pred_df) +
  geom_col(aes(x = homogamia, y = fit), fill = "orange2") + 
  geom_text(aes(x = homogamia, y = 30,
                label=as.character(round(fit,0))), 
            size = 3.5) + 
  geom_errorbar(aes(x = homogamia, y = fit,
                    ymin = ci_low, ymax = ci_high), 
                width = 0.2, colour = "black") + 
  labs(x = NULL, y = "Time allocated for unpaid work") +
  ylim(0,400) +
  theme_minimal() +
  theme(axis.text = element_text(size=10),
        axis.title = element_text(size=11, colour="gray10"),
        axis.title.y = element_text(margin = margin(t = 0, r = 15, b = 0, l = 0)))

# cm_to_pixels <- function(cm, dpi) {
#   # Centímetros a pulgadas (1 pulgada = 2.54 cm)
#   inches <- cm / 2.54
#   # Pulgadas a pixels
#   pixels <- inches * dpi
#   return(pixels)
# }
# 
# cm_to_pixels(13, 102)

ggsave(filename = "figure1.jpg", 
  plot = last_plot(), 
  width = 13, height = 10, 
  units = "cm", dpi = 300)




