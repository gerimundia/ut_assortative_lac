
pacman::p_load(readr, dplyr, tidyr, data.table, ggplot2)

# Datos ----
# https://www.indec.gob.ar/indec/web/Institucional-Indec-BasesDeDatos-9
# https://www.indec.gob.ar/indec/web/Nivel4-Tema-4-31-117

rutadatos <- "enut2021/"
base <- read_delim(paste0(rutadatos, "datos/enut2021_base.txt"), show_col_types = FALSE)

length(unique(base$ID))
base$N_MIEMBRO_SEL <- base$N_MIEMBRO

# Solo es posible identificar el nucleo conyugal primario del hogar. 

# Ego:
# Solo mujeres.
# Se excluyen personas trans. 
# Se excluyen a demandantes de cuidados.
# Se seleccionan mayores de 18 y menores de 65. 

base <- base %>% 
  select(ID,
WHOG,
WPER,
N_MIEMBRO_SEL,
EDAD_SEL,
BHCH04_SEL,
SEXO_SEL,
BHCH06_SEL,
BHCH07_SEL,
BHCH11_SEL,
BHCH12_SEL,
BHCH13_SEL,
NIVEL_EDUCATIVO_SEL,
NIVEL_EDUCATIVO_AGRUPADO,
CANT_MIEMBROS_HOGAR,
CANT_PERSONASHASTA13,
CANT_PERSONAS14A64,
CANT_PERSONAS65YMAS,
CANT_DEMANDANTES_TOTAL,
CANT_NODEMANDANTES_TOTAL,
CANT_DEMANDANTES_14A64,
CANT_DEMANDANTES_65YMAS,
BHDC_SEL,
CONDICION_ACTIVIDAD,
CONDICION_ACTIVIDAD_AGRUPADA,
TCS_GRANGRUPO_OCUPACIONYAUTOCONSUMO,
TCS_GRANGRUPO_TNR,
TCS_GRANGRUPO_PERSONALES,
TCS_GRUPO_DOMESTICO,
TCS_GRUPO_CUIDADO,
TCS_GRUPO_TNROTROSHOGARES_VOLUNTARIAS,
TSS_GRANGRUPO_OCUPACIONYAUTOCONSUMO,
TSS_GRANGRUPO_TNR,
TSS_GRANGRUPO_PERSONALES,
TSS_GRUPO_DOMESTICO,
TSS_GRUPO_CUIDADO,
TSS_GRUPO_TNROTROSHOGARES_VOLUNTARIAS,
TP_GRANGRUPO_OCUPACIONYAUTOCONSUMO,
TP_GRANGRUPO_TNR,
TP_GRUPO_DOMESTICO,
TP_GRUPO_CUIDADO,
TP_GRUPO_TNROTROSHOGARES_VOLUNTARIAS) %>% 
  filter(BHCH06_SEL==3) %>% 
  filter(BHDC_SEL==0) %>% 
  filter(EDAD_SEL>=18 & EDAD_SEL<=65)

names(base) <- tolower(names(base))
base <- data.table(base)

# Pareja de Ego:
# Se excluyen personas trans. 
# Se excluyen a demandantes de cuidados.
# Solo hombres.
# JH y conyuges (potenciales corresidentes de Ego).

miembros <- read_delim(paste0(rutadatos,"datos/enut2021_miembros.txt"), show_col_types = FALSE)

miembros <- miembros %>% 
  select(ID,
         N_MIEMBRO,
         SELECCIONADO_BI,
         BHCH03,
         BHCH04,
         BHCH05,
         BHCH06,
         BHCH07,
         BHCH08,
         BHCH11,
         BHCH12,
         BHCH13,
         BHDC,
         BHSL01,
         BHSL03,
         BHSL05,
         BHSL06,
         BHSL07) %>% 
  filter(BHCH04==1 | BHCH04==2) %>% 
  filter(BHCH06==4) %>% 
  filter(BHDC==0)

names(miembros) <- tolower(names(miembros))
miembros <- data.table(miembros)

# Guardar ----
save(miembros, base, file=paste0(rutadatos,"datos/bases.RData"))

gc()
