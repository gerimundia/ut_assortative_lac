
rm(list=ls())
gc()

pacman::p_load(readr, dplyr, data.table)
options(scipen=999)

rutadatos <- "enut2021/"

load(paste0(rutadatos,"datos/bases.RData"))


# Variables de pareja hombre de Ego -----
names(miembros)

# Educacion
# 1.	Primaria completo o menos
# 2.	Secundario incompleto
# 3.	Secundario completo
# 4.	Terciario incompleto o más

miembros[(bhch08==3) | (bhch11>=1 & bhch11<=4), educacion2:= 1]
miembros[(bhch11==5 & bhch13<=7), educacion2:=1]
miembros[(bhch11==6 & bhch12==2) | (bhch11==7 & bhch12==2), educacion2:= 2]
miembros[(bhch11==5 & bhch13>=8) | (bhch11==5 & is.na(bhch13)==T), educacion2:=2]
miembros[(bhch11==6 & bhch12==1) | (bhch11==7 & bhch12==1), educacion2:= 3]
miembros[(bhch11>=8 & bhch11<=10), educacion2:= 4]

prop.table(table(miembros$educacion2, useNA = "ifany"))
table(miembros$educacion2, miembros$bhch11, useNA = "ifany")


# Ocupacion
# 0. Ocupado
# 1. No ocupado (Desocupado o inactivo)

miembros[(bhsl01==1), ocupacion2:= 0]
miembros[(bhsl03<=2), ocupacion2:= 1]  # Inactivo
miembros[(bhsl03==3 & bhsl06==1), ocupacion2:= 1]
miembros[(bhsl03==4 & bhsl06==1), ocupacion2:= 1]

miembros[(bhsl03==3 & bhsl06==2 & bhsl07==1), ocupacion2:= 1]
miembros[(bhsl03==4 & bhsl06==2 & bhsl07==1), ocupacion2:= 1]
miembros[(bhsl03==3 & bhsl06==2 & bhsl07==2), ocupacion2:= 0]
miembros[(bhsl03==4 & bhsl06==2 & bhsl07==2), ocupacion2:= 0]
miembros[(bhsl03==3 & bhsl06==2 & bhsl07>=3), ocupacion2:= 1]  # Inactivo
miembros[(bhsl03==4 & bhsl06==2 & bhsl07>=3), ocupacion2:= 1]  # Inactivo

miembros[(bhsl03==5 & bhsl05<=5), ocupacion2:= 0]
miembros[(bhsl03==5 & bhsl05==7 ), ocupacion2:= 0]
miembros[(bhsl03==5 & (bhsl05==6 | bhsl05==8) & bhsl06==1), ocupacion2:= 1]
miembros[(bhsl03==5 & (bhsl05==6 | bhsl05==8) & bhsl06==2 & bhsl07==1), ocupacion2:= 1]
miembros[(bhsl03==5 & (bhsl05==6 | bhsl05==8) & bhsl06==2 & bhsl07==2), ocupacion2:= 0]
miembros[(bhsl03==5 & (bhsl05==6 | bhsl05==8) & bhsl06==2 & bhsl07>=3), ocupacion2:= 1]  # Inactivo

prop.table(table(miembros$ocupacion2, useNA = "ifany"))

# Edad
summary(miembros$bhch03)

# Hombres no seleccionados en base
hombres <- miembros %>% 
  rename(edad = bhch03,
         reljefe = bhch04,
         sexo = bhch05, 
         conyugal = bhch07,
         ) %>% 
  filter(seleccionado_bi==0 & sexo==2) %>% 
  select(id, n_miembro, edad, reljefe, sexo, conyugal, educacion2, ocupacion2)


# Variables de Ego -----
names(base)

# Educacion
# 1.	Primaria completo o menos
# 2.	Secundario incompleto
# 3.	Secundario completo
# 4.	Terciario incompleto o más
base[(nivel_educativo_sel<=3), educacion1:= 1]
base[(nivel_educativo_sel==4), educacion1:= 2]
base[(nivel_educativo_sel==5), educacion1:= 3]
base[(nivel_educativo_sel==6 | nivel_educativo_sel==7), educacion1:= 4]

prop.table(table(base$educacion1, useNA = "ifany"))
table(base$educacion1, base$nivel_educativo_sel, useNA = "ifany")


# Ocupacion
# 0. Ocupado
# 1. No ocupado (Desocupado o inactivo)
base[(condicion_actividad_agrupada==1), ocupacion1:= 0]
base[(condicion_actividad_agrupada==2), ocupacion1:= 1]

prop.table(table(base$ocupacion1, useNA = "ifany"))
table(base$ocupacion1, base$condicion_actividad_agrupada, useNA = "ifany")


# Edad
summary(base$edad_sel)

# Mujeres seleccionadas en base
mujeres <- base %>% 
  rename(reljefe_sel = bhch04_sel,
         conyugal_sel = bhch07_sel) %>% 
  filter(sexo_sel==1) %>% 
  select(id, whog, wper, n_miembro_sel, edad_sel, reljefe_sel, sexo_sel, 
         conyugal_sel, educacion1, ocupacion1, 
         cant_miembros_hogar, cant_demandantes_total,
         tcs_grangrupo_ocupacionyautoconsumo,  
         tcs_grangrupo_tnr, tcs_grangrupo_personales,
         tcs_grupo_domestico, tcs_grupo_cuidado,
         tcs_grupo_tnrotroshogares_voluntarias, 
         tss_grangrupo_ocupacionyautoconsumo, 
         tss_grangrupo_tnr, tss_grangrupo_personales, 
         tss_grupo_domestico, tss_grupo_cuidado,    
         tss_grupo_tnrotroshogares_voluntarias, 
         tp_grangrupo_ocupacionyautoconsumo, 
         tp_grangrupo_tnr, tp_grupo_domestico,
         tp_grupo_cuidado, tp_grupo_tnrotroshogares_voluntarias)


# Variables del hogar -----
aux <- read_delim(paste0(rutadatos,"datos/enut2021_miembros.txt"), show_col_types = FALSE)
aux <- data.table(aux)

summary(aux$BHCH03)

aux$menor18 <- 0
aux[BHCH03<=17, menor18:=1]

hogares <- aux %>% 
  group_by(ID) %>% 
  summarise(hogar_menores18 = sum(menor18))

summary(hogares$hogar_menores18)
names(hogares) <- tolower(names(hogares))
head(hogares)

# Base ----
datos <- left_join(mujeres, hombres, by="id")
datos <- left_join(datos, hogares, by="id")

# Variable censura ----
table(datos$sexo, useNA = "ifany")
table(datos$reljefe_sel, datos$reljefe, useNA = "ifany")
table(datos$sexo_sel, datos$sexo, useNA = "ifany")

# Unidas: Aquellas mujeres JH/conyuge con su pareja (conyuge/JH, respectivamente),
# independiente de su situacion conyugal.
table(datos$reljefe_sel, datos$reljefe, useNA = "ifany")
table(datos$sexo_sel, datos$sexo, useNA = "ifany")

datos$unida <- 0
datos[reljefe_sel==1 & reljefe==2, unida:=1]
datos[reljefe_sel==2 & reljefe==1, unida:=1]
table(datos$unida, useNA = "ifany")
table(datos$unida, datos$conyugal_sel, useNA = "ifany")


# Variable dependiente ----
# Tiempo de TRN por genero (minutos al dia)
names(datos)
sum(is.na(datos$tcs_grangrupo_tnr))
summary(datos$tcs_grangrupo_tnr)
summary(datos$tss_grangrupo_tnr)

# Variable independiente ----
prop.table(table(datos$educacion1, useNA = "ifany"))
prop.table(table(datos$educacion2, useNA = "ifany"))

# Homogamia
prop.table(table(datos$educacion1, datos$educacion2, useNA = "ifany"))
# 0. Homogamia
# 1. Hipogamia
# 2. Hipergamia
datos[educacion1==educacion2, homogamia:= 0]
datos[educacion1>educacion2, homogamia:= 1]
datos[educacion1<educacion2, homogamia:= 2]
prop.table(table(datos$homogamia, useNA = "ifany"))
prop.table(table(datos$homogamia))
# View(datos[c(1:50), c("educacion1", "educacion2", "homogamia")])
datos$homogamia <- factor(datos$homogamia, levels = c(0,1,2), 
                          labels=c("Homogamia","Hipogamia","Hipergamia"))
summary(lm(tcs_grangrupo_tnr ~ homogamia, data = datos))

datos %>% 
  filter(unida==1) %>% 
  group_by(homogamia) %>% 
  summarise(promedio=mean(tcs_grangrupo_tnr, na.rm=T))

# Variables de control ----

# Tipo de union
table(datos$conyugal_sel, useNA = "ifany")
table(datos$conyugal_sel, datos$conyugal, useNA = "ifany")
# 0. Casada
# 1. Unida
datos[(conyugal_sel==2 & unida==1), tipounion:=0]
datos[(conyugal_sel==1 & unida==1), tipounion:=1]
prop.table(table(datos$tipounion, useNA = "ifany"))
datos$tipounion <- factor(datos$tipounion, levels = c(0,1), 
                          labels=c("Matrimonio","Cohabitación"))
table(datos$tipounion, datos$unida, useNA = "ifany")
table(datos$conyugal_sel, datos$unida, useNA = "ifany")

# Diferencia etaria
summary(datos$edad_sel); summary(datos$edad)
datos$difetaria <- datos$edad - datos$edad_sel
summary(datos$difetaria)
hist(datos$difetaria)

# Menores en el hogar
summary(datos$hogar_menores18)
hist(datos$hogar_menores18)
# 0. No menores
# 1. 1 Menores
# 2. 2 Menores
# 3. 3o+
datos$menores18 <- 0
datos[hogar_menores18==1, menores18:=1]
datos[hogar_menores18==2, menores18:=2]
datos[hogar_menores18>=3, menores18:=3]
prop.table(table(datos$menores18, useNA = "ifany"))
datos$menores18 <- factor(datos$menores18, levels = c(0:3), 
                          labels=c("No menores","1 Menor","2 Menores","3o+ Menores"))


# Ocupacion mujer
prop.table(table(datos$ocupacion1, useNA = "ifany"))


# Cohorte de nacimiento de mujer
datos$coh <- 2021 - datos$edad_sel
summary(datos$coh)
hist(datos$coh)

datos[(coh>=1956 & coh<=1969), cohorte:=0]
datos[(coh>=1970 & coh<=1979), cohorte:=1]
datos[(coh>=1980 & coh<=1989), cohorte:=2]
datos[(coh>=1990 & coh<=2003), cohorte:=3]
prop.table(table(datos$cohorte, useNA = "ifany"))
datos$cohorte <- factor(datos$cohorte, levels = c(0:3), 
                          labels=c("1956-1969","1970-1979","1980-1989","1990-2003"))


# Datos ----
datos <- datos %>% 
  select("id", "whog", "wper", "unida", "edad_sel", "reljefe_sel",
         "sexo_sel", "educacion1", "ocupacion1",
         "edad", "reljefe", "sexo", "educacion2",
         "ocupacion2", "homogamia", "tipounion",
         "difetaria", "menores18", "cohorte",
         "tss_grangrupo_tnr", "tcs_grangrupo_tnr", 
         "tp_grangrupo_tnr")

# Se retira si ego no tiene informacion de educacion, cohorte o si 
# es unida y no hay informacion de covariables
dim(datos)
names(datos)
datos <- datos[is.na(educacion1)==F, ]
datos <- datos[is.na(cohorte)==F, ]
datos <- datos[(unida==0) | (unida==1 & is.na(ocupacion1)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(ocupacion2)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(tipounion)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(homogamia)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(menores18)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(difetaria)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(tss_grangrupo_tnr)==F), ]
datos <- datos[(unida==0) | (unida==1 & is.na(tcs_grangrupo_tnr)==F), ]


# Guardar ----
save(datos, file=paste0(rutadatos,"datos/datos.RData"))
gc()

# Tiempo social
summary(datos$tcs_grangrupo_tnr)

# Tiempo per capita
summary(datos$tcs_grangrupo_tnr[datos$tp_grangrupo_tnr==1])
