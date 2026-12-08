#SECCION 1 

library(dplyr) 

library(ggplot2) 

library(tidyr) 

library(knitr) 

if (!require(GGally)) install.packages("GGally")
library(GGally)

# Leer base 

datos <- read.csv(file.choose(), 
                  sep = ";", 
                  encoding = "Latin1") 

gua <- datos |> 
  filter(cant_insc == "Guayaquil") |> 
  mutate(across(c(edad_1, edad_2, dur_mat, hijos_1, hijos_2), 
                ~ as.numeric(.))) 

#1.a) Variables cualitativas 
#1.a.1 Nivel de instrucci??n (niv_inst1) 

# Tabla de frecuencias 

tab_niv <- gua |> 
  count(niv_inst1, name = "Frecuencia") |> 
  mutate( 
    `Frecuencia relativa` = Frecuencia / sum(Frecuencia), 
    `Frecuencia acumulada` = cumsum(Frecuencia), 
    `Frecuencia relativa acumulada` = cumsum(`Frecuencia relativa`) 
  )

kable(tab_niv, digits = 3, 
      caption = "Tabla de frecuencias: Nivel de instrucci??n (c??nyuge 1)") 

# Diagrama de barras 

ggplot(gua, aes(x = niv_inst1)) + 
  geom_bar() + 
  labs(title = "Nivel de instrucci??n (c??nyuge 1)", 
       x = "Nivel de instrucci??n", 
       y = "Frecuencia") + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

#1.a.2 Autoidentificaci??n ??tnica (p_etnica1) 

tab_etn <- gua |> 
  count(p_etnica1, name = "Frecuencia") |> 
  mutate( 
    `Frecuencia relativa` = Frecuencia / sum(Frecuencia), 
    `Frecuencia acumulada` = cumsum(Frecuencia), 
    `Frecuencia relativa acumulada` = cumsum(`Frecuencia relativa`) 
  ) 

kable(tab_etn, digits = 3, 
      caption = "Tabla de frecuencias: Autoidentificaci??n ??tnica (c??nyuge 1)") 

ggplot(gua, aes(x = p_etnica1)) + 
  geom_bar() + 
  labs(title = "Autoidentificaci??n ??tnica (c??nyuge 1)", 
       x = "Grupo ??tnico", 
       y = "Frecuencia") + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

#1.a.3 ??rea de residencia (area_1) 
tab_area <- gua |> 
  count(area_1, name = "Frecuencia") |> 
  mutate( 
    `Frecuencia relativa` = Frecuencia / sum(Frecuencia), 
    `Frecuencia acumulada` = cumsum(Frecuencia), 
    `Frecuencia relativa acumulada` = cumsum(`Frecuencia relativa`) 
  ) 

kable(tab_area, digits = 3, 
      caption = "Tabla de frecuencias: ??rea de residencia (c??nyuge 1)") 

ggplot(gua, aes(x = area_1)) + 
  geom_bar() + 
  labs(title = "??rea de residencia (c??nyuge 1)", 
       x = "??rea", 
       y = "Frecuencia") + 
  theme_minimal() 

#1.b) Variables cuantitativas 
# Funci??n para tabla de frecuencias de una variable cuantitativa 

tabla_frecuencias <- function(x, n_clases = NULL) { 
  x <- x[!is.na(x)] 
  if (is.null(n_clases)) { 
    n_clases <- nclass.Sturges(x)  # n??mero "razonable" de clases 
  } 
  
  breaks <- pretty(range(x), n = n_clases) 
  intervalos <- cut(x, breaks = breaks, 
                    right = FALSE, include.lowest = TRUE) 
  
  tabla <- as.data.frame(table(intervalos)) 
  names(tabla) <- c("Clase", "Frecuencia") 
  
  tabla |> 
    mutate( 
      `Frecuencia relativa` = Frecuencia / sum(Frecuencia), 
      `Frecuencia acumulada` = cumsum(Frecuencia), 
      `Frecuencia relativa acumulada` = cumsum(`Frecuencia relativa`) 
      
    ) 
} 

# Funci??n para resumen descriptivo 

resumen_cuant <- function(x) { 
  x <- x[!is.na(x)] 
  data.frame( 
    n        = length(x), 
    media    = mean(x), 
    mediana  = median(x), 
    minimo   = min(x), 
    maximo   = max(x), 
    varianza = var(x), 
    desv_est = sd(x), 
    Q1       = quantile(x, 0.25), 
    Q3       = quantile(x, 0.75), 
    IQR      = IQR(x) 
  ) 
  
} 

#1.b.1 Edad del hombre (edad_1) 

# Tabla de frecuencias 
tab_edad1 <- tabla_frecuencias(gua$edad_1) 

kable(tab_edad1, digits = 3, 
      caption = "Tabla de frecuencias: Edad del hombre (c??nyuge 1)") 

# Histograma 

ggplot(gua, aes(x = edad_1)) + 
  geom_histogram(bins = 10, color = "black") + 
  labs(title = "Histograma: Edad del hombre", 
       x = "Edad en a??os", 
       y = "Frecuencia") + 
  theme_minimal() 

# Ojiva (ECDF) 

ggplot(gua, aes(x = edad_1)) + 
  stat_ecdf(geom = "step") + 
  labs(title = "Ojiva: Edad del hombre", 
       x = "Edad en a??os", 
       y = "F(x)") + 
  theme_minimal() 

# Diagrama de cajas 

ggplot(gua, aes(y = edad_1)) + 
  geom_boxplot() + 
  labs(title = "Diagrama de cajas: Edad del hombre", 
       y = "Edad en a??os") + 
  theme_minimal() 

# Estad??sticas descriptivas 

kable(resumen_cuant(gua$edad_1), digits = 3, 
      caption = "Medidas descriptivas: Edad del hombre")

#1.b.2 Edad de la mujer (edad_2) 

tab_edad2 <- tabla_frecuencias(gua$edad_2) 

kable(tab_edad2, digits = 3, 
      caption = "Tabla de frecuencias: Edad de la mujer (c??nyuge 2)") 

ggplot(gua, aes(x = edad_2)) + 
  geom_histogram(bins = 10, color = "black") + 
  labs(title = "Histograma: Edad de la mujer", 
       x = "Edad en a??os", 
       y = "Frecuencia") + 
  theme_minimal() 

ggplot(gua, aes(x = edad_2)) + 
  stat_ecdf(geom = "step") + 
  labs(title = "Ojiva: Edad de la mujer", 
       x = "Edad en a??os", 
       y = "F(x)") + 
  theme_minimal() 

ggplot(gua, aes(y = edad_2)) + 
  geom_boxplot() + 
  labs(title = "Diagrama de cajas: Edad de la mujer", 
       y = "Edad en a??os") + 
  theme_minimal() 

kable(resumen_cuant(gua$edad_2), digits = 3, 
      caption = "Medidas descriptivas: Edad de la mujer") 

#1.b.3 Duraci??n del matrimonio (dur_mat) 

tab_dur <- tabla_frecuencias(gua$dur_mat) 
kable(tab_dur, digits = 3, 
      caption = "Tabla de frecuencias: Duraci??n del matrimonio") 

ggplot(gua, aes(x = dur_mat)) + 
  geom_histogram(bins = 10, color = "black") + 
  labs(title = "Histograma: Duraci??n del matrimonio", 
       x = "Duraci??n (a??os)", 
       y = "Frecuencia") + 
  theme_minimal() 

ggplot(gua, aes(x = dur_mat)) + 
  stat_ecdf(geom = "step") + 
  labs(title = "Ojiva: Duraci??n del matrimonio", 
       x = "Duraci??n (a??os)", 
       y = "F(x)") + 
  theme_minimal() 

ggplot(gua, aes(y = dur_mat)) + 
  geom_boxplot() + 
  labs(title = "Diagrama de cajas: Duraci??n del matrimonio", 
       y = "Duraci??n (a??os)") + 
  theme_minimal() 

kable(resumen_cuant(gua$dur_mat), digits = 3, 
      caption = "Medidas descriptivas: Duraci??n del matrimonio") 

# N??mero de hijos declarados por el hombre (hijos_1) 

tab_h1 <- tabla_frecuencias(gua$hijos_1) 

kable(tab_h1, digits = 3, 
      caption = "Tabla de frecuencias: N??mero de hijos (c??nyuge 1)") 

ggplot(gua, aes(x = hijos_1)) + 
  geom_histogram(binwidth = 1, color = "black") + 
  labs(title = "Histograma: N??mero de hijos (c??nyuge 1)", 
       x = "N??mero de hijos", 
       y = "Frecuencia") + 
  theme_minimal() 

ggplot(gua, aes(x = hijos_1)) + 
  stat_ecdf(geom = "step") + 
  labs(title = "Ojiva: N??mero de hijos (c??nyuge 1)", 
       x = "N??mero de hijos", 
       y = "F(x)") + 
  theme_minimal() 

ggplot(gua, aes(y = hijos_1)) + 
  geom_boxplot() + 
  labs(title = "Diagrama de cajas: N??mero de hijos (c??nyuge 1)", 
       y = "N??mero de hijos") + 
  theme_minimal() 

kable(resumen_cuant(gua$hijos_1), digits = 3, 
      caption = "Medidas descriptivas: N??mero de hijos (c??nyuge 1)") 

#1.b.5 N??mero de hijos declarados por la mujer (hijos_2) 

tab_h2 <- tabla_frecuencias(gua$hijos_2) 

kable(tab_h2, digits = 3, 
      caption = "Tabla de frecuencias: N??mero de hijos (c??nyuge 2)") 

ggplot(gua, aes(x = hijos_2)) + 
  geom_histogram(binwidth = 1, color = "black") + 
  labs(title = "Histograma: N??mero de hijos (c??nyuge 2)", 
       x = "N??mero de hijos", 
       y = "Frecuencia") + 
  theme_minimal() 

ggplot(gua, aes(x = hijos_2)) + 
  stat_ecdf(geom = "step") + 
  labs(title = "Ojiva: N??mero de hijos (c??nyuge 2)", 
       x = "N??mero de hijos", 
       y = "F(x)") + 
  theme_minimal() 

ggplot(gua, aes(y = hijos_2)) + 
  geom_boxplot() + 
  labs(title = "Diagrama de cajas: N??mero de hijos (c??nyuge 2)", 
       y = "N??mero de hijos") + 
  theme_minimal() 

kable(resumen_cuant(gua$hijos_2), digits = 3, 
      caption = "Medidas descriptivas: N??mero de hijos (c??nyuge 2)") 

#SECCI??N 2: ESTAD??STICA DESCRIPTIVA MULTIVARIANTE 

#LITERALES A-B-C 

datos <- gua %>% 
  filter(cant_insc == "Guayaquil") 

vars <- c("edad_1", "edad_2", "dur_mat", "hijos_1", "hijos_2") 

sub <- datos %>% select(all_of(vars)) 

sub <- sub %>% 
  mutate(across(everything(), ~ suppressWarnings(as.numeric(.)))) 

# Convertir a num??ricas 

sub <- sub %>% mutate(across(everything(), as.numeric)) 

sub <- sub[complete.cases(sub), ] 

# a) MATRIZ DE DISPERSI??N 

ggpairs(sub) + 
  ggtitle("Matriz de Diagramas de Dispersi??n") 

# b) OJIVAS 

sub_long <- sub %>% 
  tidyr::pivot_longer(cols = everything(), names_to = "variable", values_to = "valor") 

ggplot(sub_long, aes(x = valor, color = variable)) + 
  stat_ecdf() + 
  theme_minimal() + 
  labs(title = "Ojivas de Variables Cuantitativas", x = "Valor", y = "Frecuencia Acumulada") 

# c) DIAGRAMAS DE CAJA 

ggplot(sub_long, aes(x = variable, y = valor, fill = variable)) + 
  geom_boxplot(alpha = 0.7) + 
  theme_minimal() + 
  labs(title = "Diagramas de Caja", x = "Variable", y = "Valor") + 
  theme(legend.position = "none") 

#LITERALES D-G-H 

datos_box <- datos |> 
  select(area_1, edad_1, edad_2, dur_mat, hijos_1, hijos_2) |> 
  pivot_longer( 
    cols = c(edad_1, edad_2, dur_mat, hijos_1, hijos_2), names_to = "variable", 
    values_to = "valor" ) 

ggplot(datos_box, aes(x = variable, y = valor, fill = area_1)) + 

  geom_boxplot() + 
  labs( 
    title = "Diagramas de cajas por ??rea de residencia", x = "Variable cuantitativa", y = "Valor", 
    fill = "??rea" ) + 
  theme_minimal() 

# Literal g) Matriz de correlaci??n 

cuant <- gua |> 
  select(edad_1, edad_2, dur_mat, hijos_1, hijos_2) 
mat_cor <- cor(cuant, use = "pairwise.complete.obs") 
mat_cor 
kable(mat_cor, digits = 3, caption = "Matriz de correlaci??n entre variables cuantitativas") 

cor_long <- as.data.frame(as.table(mat_cor)) 
ggplot(cor_long, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() + 
  scale_fill_gradient2(limits = c(-1, 1)) + 
  labs( 
    title = "Matriz de correlaci??n", x = "", y = "", fill = "??" ) + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

# Literal h) Matriz de varianzas y covarianzas 

mat_cov <- cov(cuant, use = "pairwise.complete.obs") 
mat_cov 

kable(mat_cov, digits = 3, caption = "Matriz de varianzas y covarianzas") 

cov_long = as.data.frame(as.table(mat_cov)) 

ggplot(cov_long, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() + 
  labs( 
    title = "Matriz de varianzas y covarianzas", x = "", y = "", fill = "Cov" ) + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

#LITERAL E 
#Limpieza 

datos_seleccionados <- gua %>% 
  select(edad_1,edad_2,dur_mat,hijos_1,hijos_2) 

datos_seleccionados <- datos_seleccionados %>% 
  mutate(edad_1 = as.numeric(edad_1), edad_2 = as.numeric(edad_2), hijos_1 = 
           as.numeric(hijos_1), hijos_2 = as.numeric(hijos_2) 
  ) 

datos_limpios <- datos_seleccionados %>% 
  filter(!is.na(edad_1), !is.na(edad_2), !is.na(hijos_1), !is.na(hijos_2) 
  ) 

colSums(!is.na(datos_limpios)) #Datos restantes de la limpieza 

#Grafico 

datos_para_graficar <- datos_limpios %>% 
  mutate(Indice = row_number()) %>% 
  pivot_longer( 
    cols = -Indice, names_to = "NombreVariable", values_to = "Valor" ) 

ggplot(datos_para_graficar, aes(x = Indice, y = Valor, color = NombreVariable)) + 
  geom_point(alpha = 0.3, size = 1) + 
  labs( 
    title = "Dispersion Multivariante de Variables Cuantitativas", x = "indice de Observacion (N de fila)", y = "Valor Numerico", color = "Variables" ) + 
  theme_minimal() + 
  facet_wrap(~NombreVariable, scales = "free_y") + 
  theme(legend.position = "bottom")

ggplot(datos_para_graficar, aes(x = Indice, y = Valor, color = NombreVariable)) + 
  geom_point(alpha = 0.3, size = 1) + 
  labs( 
    title = "Dispersion Multivariante de Variables Cuantitativas", x = "indice de Observacion (N de fila)", y = "Valor Numerico", color = "Variables" ) + 
  theme_minimal() + 
  #facet_wrap(~NombreVariable, scales = "free_y") + 
  theme(legend.position = "bottom")

