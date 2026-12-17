# ==============================================================================
# ==============================================================================
# ==============================================================================
# ==============================================================================
# Working directory:
# For reproducibility across machines, open the repository RStudio Project (.Rproj)
# or set your local project folder path below before running the script.
# Example:
# setwd("path/to/BiologicalEducation")
# ==============================================================================

# install.packages
library(readxl);library(dplyr);library(purrr)
library(psych);library(MBESS);library(tidyverse)
library(vegan);library(ggplot2)
library(effectsize);library(tidyr)
library(factoextra);library(writexl)
library(Hmisc)
library(ggrepel);library(cluster)

#_________________________________#
# Read Excel file
ema <- read_excel("Raw_data.xlsx")
names(ema) <- as.character(unlist(ema[1, ]))
ema <- ema[-1, ]
names(ema) <- c(
  "ID",
  paste0("I", 1:28),
  "Amotivation",
  "External",
  "Introjected",
  "Identified",
  "IM_Knowledge",
  "IM_Accomplishment",
  "IM_Stimulation"
)
#________________________________#
# Basic checks
dim(ema)
names(ema)
str(ema)
head(ema)

# Total missing values
sum(is.na(ema))
# Number of students
nrow(ema)
# Number of variables
ncol(ema)

# Convertir a numéricos
ema <- ema |>
  mutate(across(-ID, as.numeric))
sapply(ema, class)

#________________________________#
#________________________________#
#________________________________#
# Estadística Descriptiva
stats_tbl <- map_dfr(
  names(ema)[30:36],
  \(v)
  data.frame(
    Scale   = v,
    Min     = min(ema[[v]]),
    Max     = max(ema[[v]]),
    Median  = median(ema[[v]]),
    IQR     = IQR(ema[[v]]),
    Mean    = mean(ema[[v]]),
    SD      = sd(ema[[v]]),
    Floor   = mean(ema[[v]] == 4) * 100,
    Ceiling = mean(ema[[v]] == 28) * 100
  )
)
Tabla1<-stats_tbl
Tabla1

#________________________________#
#________________________________#
#________________________________#
# Matriz de correlaciones
scales <- ema %>%
  select(Amotivation:IM_Stimulation)
cor_matrix <- cor(
  scales,
  method = "spearman",
  use = "pairwise.complete.obs"
)

# ==========================================
# TABLA 2. Correlaciones de Spearman
# Corrección de Holm
# ==========================================
# Correlaciones de Spearman y valores p
cor_results <- Hmisc::rcorr(
  as.matrix(scales),
  type = "spearman"
)
# Matriz de correlaciones
rho <- cor_results$r
# Valores p originales
p_original <- cor_results$P
# Seleccionar 21 comparaciones únicas
idx <- lower.tri(p_original)
# Corrección de Holm
p_holm <- p.adjust(
  p_original[idx],
  method = "holm"
)

# Crear matriz de valores p ajustados
p_holm_matrix <- matrix(
  NA_real_,
  nrow = nrow(p_original),
  ncol = ncol(p_original),
  dimnames = dimnames(p_original)
)

# Incorporar valores ajustados
p_holm_matrix[idx] <- p_holm

# Completar matriz simétrica
p_holm_matrix[upper.tri(p_holm_matrix)] <-
  t(p_holm_matrix)[upper.tri(p_holm_matrix)]

# Crear matriz de correlaciones formateada
Tabla2 <- matrix(
  "",
  nrow = nrow(rho),
  ncol = ncol(rho),
  dimnames = dimnames(rho)
)

# Incorporar coeficientes y significancia
for (i in seq_len(nrow(rho))) {
  for (j in seq_len(ncol(rho))) {
    if (i == j) {
      Tabla2[i, j] <- "1.00"
    } else {
      p <- p_holm_matrix[i, j]
      estrellas <- ifelse(
        p < 0.001, "***",
        ifelse(
          p < 0.01, "**",
          ifelse(p < 0.05, "*", "")
        )
      )
      
      Tabla2[i, j] <- paste0(
        sprintf("%.2f", rho[i, j]),
        estrellas
      )
    }
  }
}

# Mostrar tabla
print(Tabla2, quote = FALSE)

# Tabla completa de correlaciones
resultados_correlaciones <- data.frame(
  Comparacion = paste(
    rownames(rho)[row(rho)[idx]],
    colnames(rho)[col(rho)[idx]],
    sep = " - "
  ),
  Rho = rho[idx],
  p_original = p_original[idx],
  p_Holm = p_holm
)

# Ordenar por significancia ajustada
resultados_correlaciones <- resultados_correlaciones %>%
  arrange(p_Holm)

# Mostrar todos los resultados
print(
  resultados_correlaciones,
  digits = 6,
  row.names = FALSE
)


#________________________________#
# Identificación de los ítems
scales <- list(
  Amotivation       = c("I5","I12","I19","I26"),
  External          = c("I1","I8","I15","I22"),
  Introjected       = c("I7","I14","I21","I28"),
  Identified        = c("I3","I10","I17","I24"),
  IM_Knowledge      = c("I2","I9","I16","I23"),
  IM_Accomplishment = c("I6","I13","I20","I27"),
  IM_Stimulation    = c("I4","I11","I18","I25")
)

# Confiabilidad de las escalas
reliability <- map_dfr(
  names(scales),
  function(s){
    dat <- ema[, scales[[s]]]
    alpha_val <- psych::alpha(dat)$total$raw_alpha
    omega_val <- psych::omega(
      dat,
      nfactors = 1,
      plot = FALSE
    )$omega.tot
    data.frame(
      Scale = s,
      Alpha = alpha_val,
      Omega = omega_val
    )
  }
)
Tabla3<-reliability %>%
  mutate(
    Alpha = round(Alpha, 3),
    Omega = round(Omega, 3)
  )

#Internal consistency for the current sample (N = 214) was good
#to excellent across the seven AMS subscales, with Cronbach’s alpha 
#coefficients ranging from 0.810 to 0.926 and McDonald’s omega 
#coefficients ranging from 0.813 to 0.927.

#________________________________#
# Gráfica
plot_data <- ema %>%
  select(
    Amotivation,
    External,
    Introjected,
    Identified,
    IM_Knowledge,
    IM_Accomplishment,
    IM_Stimulation
  ) %>%
  pivot_longer(
    everything(),
    names_to = "Scale",
    values_to = "Score"
  )

plot_data$Scale <- factor(
  plot_data$Scale,
  levels = c(
    "IM_Stimulation",
    "IM_Accomplishment",
    "IM_Knowledge",
    "Identified",
    "Introjected",
    "External",
    "Amotivation"
  ),
  labels = c(
    "IM to Experience Stimulation (E)",
    "IM to Accomplish (L)",
    "IM to Know (C)",
    "Identified Regulation (D)",
    "Introjected Regulation (T)",
    "External Regulation (X)",
    "Amotivation (A)"
  )
)
cols <- c(
  "#B2182B",
  "#D6604D",
  "#E6A57E",
  "#A6C8D8",
  "#5A98B8",
  "#2F6DA8",
  "#083D77"
)

g1<-ggplot(plot_data,
       aes(x = Score,
           y = Scale,
           fill = Scale)) +
  geom_violin(
    trim = FALSE,
    colour = "grey20",
    linewidth = 0.5
  ) +
  geom_boxplot(
    width = 0.15,
    fill = "white",
    outlier.shape = NA
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 23,
    size = 3,
    fill = "#F4B000",
    colour = "black",
    aes(shape = "Mean")
  ) +
  scale_fill_manual(values = cols) +
  scale_shape_manual( values = 23,name = NULL) +
  scale_x_continuous(
    limits = c(4, 28),
    breaks = seq(4, 28, 4)
  ) +
  labs(
    x = "Composite Subscale Score (range: 4–28)",
    y = NULL
  ) +
  guides(
    fill  = "none",
    shape = guide_legend(title = NULL)
  )+
  theme_bw(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      colour = "grey80",
      linetype = "dashed",
      plot.margin = margin(15, 20, 15, 30)
    ),
    legend.position = c(.90, .08),
    legend.background = element_rect(
      fill = "white",
      colour = "grey80"
    )
  )
g1

#__________________________________________#
#__________________________________________#
#__________________________________________#
# Non-Metric Multidimensional Scaling (NMDS)
mot <- ema[, 30:36]
# Estandarización mediante puntuaciones z
mot_z <- scale(mot)
# Calcular distancias euclidianas
dist_mot <- dist(mot_z, method = "euclidean")
# Semilla para reproducibilidad
set.seed(123)
# NMDS
nmds <- metaMDS(
  dist_mot,
  k = 2,
  trymax = 100,
  trace = FALSE
)

# Evaluar el ajuste
nmds$stress
# Información del modelo
nmds
NMDS<-nmds$stress

#________________________________________#
# Environmental fitting

fit <- envfit(
  nmds,
  mot_z,
  permutations = 999
)
# Extraer resultados estadísticos

resultados_envfit <- data.frame(
  Subscale = names(fit$vectors$r),
  R2 = fit$vectors$r,
  p_value = fit$vectors$pvals
)

# Ordenar por R2
resultados_envfit <- resultados_envfit %>%
  arrange(desc(R2))

# Mostrar resultados
print(resultados_envfit)

# Coordenadas de los estudiantes
sitios <- as.data.frame(
  scores(nmds, display = "sites")
)

# Identificar estudiantes
sitios$ID <- ema$ID

# Verificar
head(sitios)
dim(sitios)


# Coordinates
vec <- as.data.frame(scores(fit, display = "vectors"))
vec$Scale <- rownames(vec)

# Ampliar los vectores para mejorar su visualización
factor_escala <- 3

vec <- vec %>%
  mutate(
    NMDS1_plot = NMDS1 * factor_escala,
    NMDS2_plot = NMDS2 * factor_escala
  )

cols <- c(
  Amotivation         = "#c0392b",
  External            = "#e67e22",
  Introjected         = "#f1c40f",
  Identified          = "#27ae60",
  IM_Knowledge        = "#2980b9",
  IM_Accomplishment   = "#8e44ad",
  IM_Stimulation      = "#16a085"
)

# Gráfica
vec <- vec %>%
  mutate(
    label_x = case_when(
      Scale == "Amotivation"       ~ NMDS1_plot,
      Scale == "External"          ~ NMDS1_plot,
      Scale == "Introjected"       ~ NMDS1_plot-0.85,
      Scale == "Identified"        ~ NMDS1_plot,
      Scale == "IM_Accomplishment" ~ NMDS1_plot-1.2,
      Scale == "IM_Stimulation"    ~ NMDS1_plot-0.5,
      Scale == "IM_Knowledge"      ~ NMDS1_plot,
      TRUE ~ NMDS1_plot
    ),
    
    label_y = case_when(
      Scale == "Amotivation"       ~ NMDS2_plot + 0.25,
      Scale == "External"          ~ NMDS2_plot + 0.25,
      Scale == "Introjected"       ~ NMDS2_plot + 0.2,
      Scale == "Identified"        ~ NMDS2_plot + 0.25,
      Scale == "IM_Accomplishment" ~ NMDS2_plot - 0.25,
      Scale == "IM_Stimulation"    ~ NMDS2_plot-0.25 ,
      Scale == "IM_Knowledge"      ~ NMDS2_plot-0.25,
      TRUE ~ NMDS2_plot
    )
  )

# Calcular el rango total en X considerando puntos, flechas y etiquetas
x_vals <- c(
  sitios$NMDS1,
  0,
  vec$NMDS1_plot,
  vec$label_x
)

rango_x <- range(x_vals, na.rm = TRUE)
margen_x <- diff(rango_x) * 0.15  # 15% de aire extra a cada lado (ajusta este factor)

g2 <- ggplot(vec, aes(NMDS1_plot, NMDS2_plot, color = Scale)) +
  geom_hline(
    yintercept = 0,
    color = "grey85",
    linewidth = 0.35
  ) +
  # Estudiantes
  geom_point(
    data = sitios,
    aes(x = NMDS1, y = NMDS2),
    inherit.aes = FALSE,
    color = "grey55",
    alpha = 0.45,
    size = 1.5
  ) +
  geom_vline(
    xintercept = 0,
    color = "grey85",
    linewidth = 0.35
  ) +
  # Flechas
  geom_segment(
    aes(
      x = 0,
      y = 0,
      xend = NMDS1_plot,
      yend = NMDS2_plot
    ),
    linewidth = 0.75,
    arrow = arrow(
      length = unit(0.18, "cm"),
      type = "closed"
    )
  ) +
  geom_point(size = 2.3) +
  # Etiquetas
  geom_text(
    aes(
      x = label_x,
      y = label_y,
      label = Scale
    ),
    color = "black",
    size = 3.2,
    hjust = 0.5,
    vjust = 0.5,
    show.legend = FALSE
  ) +
  scale_color_manual(values = cols) +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 6)
  ) +
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 6)
  ) +
  labs(
    x = "NMDS1",
    y = "NMDS2",
    title = "Motivational Structure of AMS Subscales",
    subtitle = paste0(
      "NMDS, Stress = ",
      round(nmds$stress, 3)
    )
  ) +
  # Amplía el eje X manteniendo proporción 1:1 con NMDS2
  coord_equal(
    xlim = c(rango_x[1] - margen_x, rango_x[2] + margen_x),
    clip = "off"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(size = 12),
    axis.text = element_text(color = "black"),
    plot.margin = margin(20, 45, 20, 45)
  )

print(g2)

#__________________________# 
#__________________________# 
#__________________________# 
# Análisis de clústeres 
mot <- ema[, 30:36]
mot_z <- scale(mot)
# Distancias euclidianas
d <- dist(mot_z, method = "euclidean")
# cluster analysis
hc <- hclust(d, method = "ward.D2")
cluster <- cutree(hc, k = 2)
#plot(hc,hang = -1,cex = 0.7,main = "Hierarchical clustering of students")

# Evaluación del ancho de silueta para Ward.D2
resultados_silueta <- data.frame(
  k = 2:6,
  Silhouette = NA_real_
)

for (i in seq_along(2:6)) {
  k <- (2:6)[i]
  grupos <- cutree(hc, k = k)
  sil <- silhouette(grupos, d)
  resultados_silueta$Silhouette[i] <-
    summary(sil)$avg.width
}

# Mostrar resultados
print(resultados_silueta)

# Número óptimo de clústeres
k_optimo <- resultados_silueta$k[
  which.max(resultados_silueta$Silhouette)
]
k_optimo

# Visualización
g_silueta <- ggplot(
  resultados_silueta,
  aes(x = k, y = Silhouette)
) +
  
  geom_line(
    color = "#1B4965",
    linewidth = 1
  ) +
  
  geom_point(
    color = "#E76F51",
    size = 3.5
  ) +
  
  geom_text(
    aes(label = sprintf("%.3f", Silhouette)),
    vjust = -0.8,
    size = 3
  ) +
  
  scale_x_continuous(breaks = 2:6) +
  
  labs(
    x = "Number of clusters",
    y = "Average silhouette width",
    title = "Optimal Number of Clusters",
    subtitle = "Hierarchical clustering using Ward.D2"
  ) +
  
  theme_classic(base_size = 14)
print(g_silueta)

#________________________________________#
# Estadística descriptiva por conglomerado
#________________________________________#

vars <- c(
  "Amotivation","External",
  "Introjected", "Identified",
  "IM_Knowledge","IM_Accomplishment",
  "IM_Stimulation")

# Asignar los conglomerados a cada estudiante
ema$cluster <- cutree(hc, k = 2)

# Tamaño de los conglomerados
table(ema$cluster)

# Estadísticos descriptivos
descriptivos <- ema %>%
  group_by(cluster) %>%
  summarise(
    across(
      all_of(vars),
      list(
        Mean = ~mean(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

# Organizar resultados
tabla_descriptiva <- descriptivos %>%
  pivot_longer(
    cols = -cluster,
    names_to = c("Scale", ".value"),
    names_pattern = "^(.*)_(Mean|SD|Median)$"
  ) %>%
  arrange(Scale, cluster)

# Mostrar resultados
print(tabla_descriptiva, n = 14)

lapply(vars, function(v){
  model <- aov(
    as.formula(
      paste(v, "~ factor(cluster)")
    ),
    data = ema
  )
  
  eta_squared(model)
})

#________________________________________#
# Eta cuadrado descriptivo
#________________________________________#

eta_descriptivo <- function(x, grupo) {
  datos <- data.frame(
    x = x,
    grupo = grupo
  ) %>%
    filter(
      !is.na(x),
      !is.na(grupo)
    )
  
  media_general <- mean(datos$x)
  
  medias_grupo <- datos %>%
    group_by(grupo) %>%
    summarise(
      n = n(),
      media = mean(x),
      .groups = "drop"
    )
  
  SS_between <- sum(
    medias_grupo$n *
      (medias_grupo$media - media_general)^2
  )
  
  SS_total <- sum(
    (datos$x - media_general)^2
  )
  if (SS_total == 0) {
    return(NA_real_)
  }
  SS_between / SS_total
}

# Calcular para las siete subescalas
resultados_eta <- data.frame(
  Scale = vars,
  Eta2 = sapply(
    vars,
    function(v) {
      eta_descriptivo(
        ema[[v]],
        ema$cluster
      )
    }
  )
)

# Mostrar resultados
print(resultados_eta)


#________________________________________#
# Nivel general de motivación regulada
#________________________________________#

vars_reguladas <- c(
  "External", "Introjected",
  "Identified","IM_Knowledge",
  "IM_Accomplishment","IM_Stimulation"
)

# Media de las seis dimensiones por estudiante
ema$motivation_level <- rowMeans(
  ema[, vars_reguladas],
  na.rm = FALSE
)

# Resumen por conglomerado
nivel_clusters <- ema %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    Mean = mean(motivation_level, na.rm = TRUE),
    SD = sd(motivation_level, na.rm = TRUE),
    Median = median(motivation_level, na.rm = TRUE),
    .groups = "drop"
  )

print(nivel_clusters)


#________________________________________#
# Comparación de la forma de los perfiles
#________________________________________#

# Centrar las puntuaciones dentro de cada estudiante
perfil_centrado <- ema %>%
  mutate(
    across(
      all_of(vars_reguladas),
      ~ .x - motivation_level,
      .names = "{.col}_centered"
    )
  )

# Obtener las medias centradas por conglomerado
resumen_centrado <- perfil_centrado %>%
  group_by(cluster) %>%
  summarise(
    across(
      ends_with("_centered"),
      ~ mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  ) %>%
  pivot_longer(
    -cluster,
    names_to = "Scale",
    values_to = "Centered_Mean"
  ) %>%
  mutate(
    Scale = sub("_centered$", "", Scale)
  )

print(resumen_centrado, n = 12)

comparacion_perfiles <- resumen_centrado %>%
  pivot_wider(
    names_from = cluster,
    values_from = Centered_Mean,
    names_prefix = "Cluster_"
  ) %>%
  mutate(
    Difference = Cluster_1 - Cluster_2
  )

print(comparacion_perfiles)


#_________________________________#
ema$cluster <- cutree(hc, k = 2)

perfil <- ema %>%
  group_by(cluster) %>%
  summarise(
    across(
      all_of(vars),
      list(
        Mean = ~mean(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE),
        n = ~sum(!is.na(.x))
      ),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -cluster,
    names_to = c("Scale", ".value"),
    names_pattern = "^(.*)_(Mean|SD|n)$"
  ) %>%
  mutate(
    SE = SD / sqrt(n),
    CI = qt(0.975, df = n - 1) * SE,
    Lower = Mean - CI,
    Upper = Mean + CI,
    Scale = factor(
      Scale,
      levels = vars,
      labels = c(
        "Amotivation",
        "External Regulation",
        "Introjected Regulation",
        "Identified Regulation",
        "IM to Know",
        "IM to Accomplish",
        "IM to Experience Stimulation"
      )
    )
  )

perfil$Scale <- factor(
  as.character(perfil$Scale),
  levels = c(
    "Amotivation",
    "External Regulation",
    "Introjected Regulation",
    "Identified Regulation",
    "IM to Know",
    "IM to Accomplish",
    "IM to Experience Stimulation"
  )
)

g3 <- ggplot(
  perfil,
  aes(
    x = Scale,
    y = Mean,
    color = factor(cluster)
  )
) +
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.15,
    linewidth = 0.5,
    position = position_dodge(width = 0.5)
  ) +
  geom_point(
    size = 1.5,
    position = position_dodge(width = 0.5)
  ) +
  scale_color_manual(
    values = c("#1B4965", "#E76F51"),
    labels = c(
      "Cluster 1 (n = 147)",
      "Cluster 2 (n = 67)"
    )
  ) +
  labs(
    x = NULL,
    y = "Mean score (95% CI)",
    color = NULL
  ) +
  theme_classic(base_size = 16) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 13),
    axis.text.x = element_text(
      angle = 35,
      hjust = 1,
      face = "bold"
    ),
    axis.text.y = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold")
  )

g3

#__________________________# 
#__________________________# 
#__________________________# 
# Resultados Finales

# Gráficas
g1     # Gráfica de violín y caja
g2     # NMDS
g3     # Gráfica de perfiles de clústeres

ggsave("Figure1.tiff",
  plot = g1,width = 11,height = 6,units = "in",
  dpi = 300,compression = "lzw",bg = "white")
ggsave("Figure2.tiff",
       plot = g2,width = 11,height = 6,units = "in",
       dpi = 300,compression = "lzw",bg = "white")
ggsave("Figure3.tiff",
       plot = g3,width = 11,height = 6,units = "in",
       dpi = 300,compression = "lzw",bg = "white")

# Tablas
Tabla1 # Estadística Descriptiva
Tabla2 # Matriz de correlaciones
Tabla3 # Confiabilidad de las escalas

# Nota: Tabla2 (matriz de correlaciones) tiene nombres de fila que conviene conservar
tabla2_df <- data.frame(
  Variable = rownames(Tabla2),
  Tabla2,
  row.names = NULL,
  check.names = FALSE
)

# Guardamos las tablas
write_xlsx(
  list(
    Tabla1_Descriptivos = Tabla1,
    Tabla2_Correlaciones = tabla2_df,
    Tabla3_Confiabilidad  = Tabla3
  ),
  path = "Tablas_Resultados.xlsx"
)


#___________________________#
#___________________________#
#___________________________#
# Otros análisis
# Análisis factorial
names(ema)
dim(ema)

library(lavaan)

# Modelo CFA de siete factores
modelo_7f <- '
  Amotivation =~ I5 + I12 + I19 + I26
  External =~ I1 + I8 + I15 + I22
  Introjected =~ I7 + I14 + I21 + I28
  Identified =~ I3 + I10 + I17 + I24
  IM_Knowledge =~ I2 + I9 + I16 + I23
  IM_Accomplishment =~ I6 + I13 + I20 + I27
  IM_Stimulation =~ I4 + I11 + I18 + I25
'
# Ajustar el modelo
fit_7f <- cfa(
  modelo_7f,
  data = ema,
  ordered = paste0("I", 1:28),
  estimator = "WLSMV",
  std.lv = TRUE
)

# Índices de ajuste
fitMeasures(
  fit_7f,
  c(
    "cfi.scaled",
    "tli.scaled",
    "rmsea.scaled",
    "srmr"
  )
)

# Correlaciones entre factores latentes
lavInspect(fit_7f, "cor.lv")


# Modelo de seis factores
modelo_6f <- '
  Amotivation =~ I5 + I12 + I19 + I26
  External =~ I1 + I8 + I15 + I22

  Introjected_Accomplishment =~
    I7 + I14 + I21 + I28 +
    I6 + I13 + I20 + I27

  Identified =~ I3 + I10 + I17 + I24
  IM_Knowledge =~ I2 + I9 + I16 + I23
  IM_Stimulation =~ I4 + I11 + I18 + I25
'

fit_6f <- cfa(
  modelo_6f,
  data = ema,
  ordered = paste0("I", 1:28),
  estimator = "WLSMV",
  std.lv = TRUE
)

fitMeasures(
  fit_6f,
  c(
    "cfi.scaled",
    "tli.scaled",
    "rmsea.scaled",
    "srmr"
  )
)

# Hacemos la prueba para verificar si el modelo de siete factores es significativamente mejor que el de seis factores
lavTestLRT(
  fit_7f,
  fit_6f
)

# Así pues, tenemos evidencia de que el modelo de siete factores es significativamente mejor que el de seis factores, lo que respalda la estructura original del AMS.

# Validez discriminante
library(semTools)

htmt_result <- htmt(
  modelo_7f,
  data = ema,
  ordered = paste0("I", 1:28)
)

round(htmt_result, 3)

#HTMT < 0.85: evidencia favorable de validez discriminante.
#HTMT entre 0.85 y 0.90: zona de preocupación.
#HTMT > 0.90: posible falta de validez discriminante.

# Calculamos la correlación entre Introjected y IM_Accomplishment (para comparar con Nuñez)
cor.test(
  ema$Introjected,
  ema$IM_Accomplishment,
  method = "pearson"
)


#________________________________#
# Análisis de clústers centrados

# Seleccionar las seis dimensiones motivacionales
mot_centrado <- ema %>%
  select(all_of(vars_reguladas))

# Centrar las puntuaciones dentro de cada estudiante
mot_centrado <- sweep(
  as.matrix(mot_centrado),
  1,
  rowMeans(mot_centrado),
  FUN = "-"
)

# Distancias euclidianas
d_centrado <- dist(
  mot_centrado,
  method = "euclidean"
)

# Clustering jerárquico Ward.D2
hc_centrado <- hclust(
  d_centrado,
  method = "ward.D2"
)

# Evaluar soluciones de 2 a 6 clústeres
resultados_silueta_centrado <- data.frame(
  k = 2:6,
  Silhouette = sapply(2:6, function(k) {
    grupos <- cutree(hc_centrado, k = k)
    summary(silhouette(grupos, d_centrado))$avg.width
  })
)

print(resultados_silueta_centrado)

# Clústeres obtenidos con puntuaciones centradas
cluster_centrado <- cutree(hc_centrado, k = 2)

# Comparación con los clústeres originales
library(mclust)

adjustedRandIndex(
  ema$cluster,
  cluster_centrado
)

table(
  Original = ema$cluster,
  Centrado = cluster_centrado
)

# Puntuaciones compuestas por estudiante
ema <- ema %>%
  mutate(
    Autonomous = rowMeans(
      select(., Identified, IM_Knowledge,
             IM_Accomplishment, IM_Stimulation)
    ),
    Controlled = rowMeans(
      select(., External, Introjected)
    )
  )

# Estadísticos descriptivos por clúster
resumen_motivacion <- ema %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    Autonomous_Mean = mean(Autonomous),
    Autonomous_SD = sd(Autonomous),
    Controlled_Mean = mean(Controlled),
    Controlled_SD = sd(Controlled),
    .groups = "drop"
  )

print(resumen_motivacion)

# Estadísticos de los ítems de Regulación Externa
ema %>%
  select(I1, I8, I15, I22) %>%
  summarise(
    across(
      everything(),
      list(
        Mean = ~mean(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Item", ".value"),
    names_pattern = "^(I[0-9]+)_(Mean|SD|Median)$"
  )

#__________________________#
library(fpc)

# Semilla para reproducibilidad
set.seed(123)

# Bootstrap de estabilidad
estabilidad <- clusterboot(
  as.matrix(mot_z),
  B = 500,
  bootmethod = "boot",
  clustermethod = hclustCBI,
  method = "ward.D2",
  k = 2,
  seed = 123
)

# Resultados de estabilidad
estabilidad$bootmean

#Jaccard ≥ 0.85: estabilidad alta.
#0.75 ≤ Jaccard < 0.85: estabilidad razonable.
#0.60 ≤ Jaccard < 0.75: estabilidad moderada.
#Jaccard < 0.60: estabilidad débil.

# Tamaños de los clústeres obtenidos mediante clusterboot
table(estabilidad$result$partition)

# Comparación con la clasificación original
table(
  Original = ema$cluster,
  Bootstrap = estabilidad$result$partition
)

#_______________________#

