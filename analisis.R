
rm(list=ls())
gc()

pacman::p_load(sampleSelection, dplyr, ggplot2, stargazer, 
               questionr, survey, car)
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
  group_by(ocupacion2) %>% 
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
modelo <- tss_grangrupo_tnr ~ homogamia + as.factor(educacion1) + 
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

## Modelo de seleccion manual ----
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

## Modelo 2da etapa ----

# Inverse Mills ratio
datos$xb <- predict(modelo_seleccion, type = "link")
datos$mills <- dnorm(datos$xb) / pnorm(datos$xb)
summary(datos$mills)

datos_unidas <- subset(datos, unida == 1)

svy_design_unidas <- svydesign(
  id = ~1,
  weights = ~wper,
  data = datos_unidas)

### Modelo 2da etapa 1 ----
modelo1 <- svyglm(
  tss_grangrupo_tnr ~ homogamia + cohorte + as.factor(educacion1) + 
  ocupacion1 + ocupacion2 + tipounion + menores18 + difetaria + mills,
  design = svy_design_unidas
)

summary(modelo1)
# Inverse Mills ratio is not statistically different 
# from zero --- not selection bias.

vif(modelo1)


### Modelo 2da etapa 2 ----
modelo2 <- svyglm(
  tss_grangrupo_tnr ~ homogamy + as.factor(educacion1) + 
    ocupacion1 + ocupacion2 + tipounion + menores18 + difetaria + mills,
  design = svy_design_unidas
)

summary(modelo2)
# Inverse Mills ratio is not statistically different 
# from zero --- not selection bias.

vif(modelo2)


### Modelo 2da etapa baseline ----
modelobase <- svyglm(
  tss_grangrupo_tnr ~ homogamia + mills,
  design = svy_design_unidas
)

summary(modelobase)
# Inverse Mills ratio is not statistically different 
# from zero --- not selection bias.

vif(modelobase)


# Graficos ----

## Figure 1 ----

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
  se = pred$se.fit) %>%    
mutate(ci_low = fit - 1.96 * se,
       ci_high = fit + 1.96 * se)

pred_df

# En espaniol
pred_df$homo <- NA_character_
pred_df$homo[pred_df$homogamia == "Homogamy"] <- "Homogamia"
pred_df$homo[pred_df$homogamia == "Hypergamy"] <- "Hipergamia"
pred_df$homo[pred_df$homogamia == "Hypogamy"] <- "Hipogamia"

ggplot(pred_df) +
  geom_col(aes(x = homo, y = fit), fill = "orange2") + 
  geom_text(aes(x = homo, y = 30,
                label=as.character(round(fit,0))), 
            size = 3.5) + 
  geom_errorbar(aes(x = homo, y = fit,
                    ymin = ci_low, ymax = ci_high), 
                width = 0.2, colour = "black") + 
  # labs(x = NULL, y = "Time allocated for unpaid work") +
  labs(x = NULL, y = "Tiempo de trabajo no remunerado") +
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

ggsave(
  # filename = "figure1.jpg",
  filename = "grafico1.jpg", 
  plot = last_plot(), 
  width = 13, height = 10, 
  units = "cm", dpi = 300)

## Figure 2 ----
categorias_homogamia = levels(svy_design_unidas$variables$homogamy)
primera_educacion = as.factor(4)
primera_ocupacion1 = 0
primera_ocupacion2 = 0
primera_tipounion = levels(svy_design_unidas$variables$tipounion)[1]
primera_menores18 = levels(svy_design_unidas$variables$menores18)[1]
media_difetaria = mean(svy_design_unidas$variables$difetaria, na.rm = TRUE)
media_mills = mean(svy_design_unidas$variables$mills, na.rm = TRUE)

valores <- data.frame(
  homogamy = factor(categorias_homogamia, levels = levels(svy_design_unidas$variables$homogamy)),
  educacion1 = factor(rep(primera_educacion, length(categorias_homogamia)), 
                      levels = as.factor(c(1:4))),
  ocupacion1 = factor(rep(primera_ocupacion1, length(categorias_homogamia)), 
                      levels = as.factor(c(0,1))),
  ocupacion2 = factor(rep(primera_ocupacion2, length(categorias_homogamia)), 
                      levels = as.factor(c(0,1))),
  tipounion = factor(rep(primera_tipounion, length(categorias_homogamia)), 
                     levels = levels(svy_design_unidas$variables$tipounion)),
  menores18 = factor(rep(primera_menores18, length(categorias_homogamia)), 
                     levels = levels(svy_design_unidas$variables$menores18)),
  difetaria = media_difetaria,
  mills = media_mills)

predicciones <- as.data.frame(predict(modelo2, newdata = valores, type = "response"))

pred_df <- data.frame(
  homogamia = categorias_homogamia,
  fit = predicciones$response,
  se = predicciones$SE) %>% 
  mutate(ci_low = fit - 1.96 * se,
         ci_high = fit + 1.96 * se)

ggplot(pred_df) +
  geom_point(aes(x = homogamia, y = fit), colour="deepskyblue4", size=5) +
  geom_errorbar(aes(x = homogamia, y = fit,
                    ymin = ci_low, ymax = ci_high),
                width = 0.2, linewidth = 0.8, colour="grey20") +
  ylim(100,300) + 
  labs(x = NULL, y = "Time allocated for unpaid work") +
  theme_minimal() +
  theme(axis.text = element_text(size=10),
        axis.title = element_text(size=11, colour="gray10"),
        axis.title.y = element_text(margin = margin(t = 0, r = 15, b = 0, l = 0)))

ggsave(filename = "figure2.jpg", 
       plot = last_plot(), 
       width = 13, height = 10, 
       units = "cm", dpi = 300)

# Time for unpaid work by educational homogamy for highly educated married women 
# (with incomplete university education or more), employed, with no children in 
# the household, whose partner is also employed and have a mean spousal age gap. 


# MODELO 2 -----

summary(svyglm(tss_grangrupo_tnr ~ as.factor(educacion1),
  design = svy_design_unidas))

## Modelo de seleccion manual ----
datos$unida <- as.integer(datos$unida)

svy_design <- svydesign(
  weights = ~wper, 
  ids = ~1,
  data = datos
)

modelo_seleccion <- svyglm(
  unida ~ as.factor(educacion1),
  design = svy_design,
  family = binomial(link = "probit")
)

summary(modelo_seleccion)

## Modelo 2da etapa ----

# Inverse Mills ratio
datos$xb <- predict(modelo_seleccion, type = "link")
datos$mills <- dnorm(datos$xb) / pnorm(datos$xb)
summary(datos$mills)

datos_unidas <- subset(datos, unida == 1)

svy_design_unidas <- svydesign(
  id = ~1,
  weights = ~wper,
  data = datos_unidas)

### Modelo 2da etapa 1 ----
modelo2 <- svyglm(
  tss_grangrupo_tnr ~ homogamia + cohorte + 
    ocupacion1 + ocupacion2 + tipounion + 
    menores18 + difetaria + mills,
  design = svy_design_unidas
)

summary(modelo2)
# Inverse Mills ratio is not statistically different 
# from zero --- not selection bias.

vif(modelo1)


### Modelo 2da etapa 2 ----
modelo2 <- svyglm(
  tss_grangrupo_tnr ~ homogamy + as.factor(educacion1) + 
    ocupacion1 + ocupacion2 + tipounion + menores18 + difetaria + mills,
  design = svy_design_unidas
)

summary(modelo2)
# Inverse Mills ratio is not statistically different 
# from zero --- not selection bias.

vif(modelo2)

