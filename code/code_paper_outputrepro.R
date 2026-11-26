library(dplyr)
library(lubridate)
library(ggplot2)
library(ggpubr)
library(readxl)
library(janitor)
library(here)
# cargar  libreria de ggarrange
library(ggpubr)
library(tidyverse)
library(lubridate)
library(scales)

# =========================================================
# PATHS
# =========================================================

tallas_path <- "~/IEO/FEMP_04/outputs/tallas_13_26.RDS"
cpue_path   <- "~/IEO/FEMP_04/outputs/CPUE_1726.csv"
densidad_path <- "~/IEO/FEMP_04/outputs/D15_17_26.csv"
chla_path   <- "~/IEO/FEMP_04/Data/Ambientales_Data/Clorofila_data/Medidas Clorofila a_playa.xlsx"

tallas13_25 <- readRDS(tallas_path)

cpue_1726 <- read.csv(cpue_path) %>%
  mutate(Date = as.Date(Date))

dens1726 <- read.csv(densidad_path) %>%
  mutate(Date = as.Date(Date))

ChlData <- read_excel(
  chla_path,
  sheet = "RESULTADOS_CLOROFILA",
  skip = 3
) %>%
  mutate(Fecha = as.Date(as.numeric(Fecha), origin = "1899-12-30")) %>%
  clean_names()



# =============================================================================
# SCRIPT: Reproducción de gráficos pesquería 2018-2024
# Especies: Invertebrados marinos (densidad, CPUE, % ind > 25mm)
# =============================================================================

# Asumiendo que ya tienes cargados:
# tallas13_25, cpue_1726, dens1726

# PASO 1: Preparar datos de DENSIDAD (2018-2024)
# ============================================================
dens_2018_24 <- dens1726 %>%
  mutate(
    Date = as.Date(Date),
    Año = year(Date),
    Mes = month(Date)
  ) %>%
  filter(Año >= 2018 & Año <= 2024) %>%
  # Agrupar por mes-año para obtener media de densidad
  group_by(Año, Mes) %>%
  summarise(
    Densidad_media = mean(Densidad, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Recrear fecha para plotear
  mutate(
    Fecha = make_date(Año, Mes, 1)
  ) %>%
  drop_na(Densidad_media)


# PASO 2: Preparar datos de CPUE (2018-2024)
# ============================================================
cpue_2018_24 <- cpue_1726 %>%
  mutate(
    Date = as.Date(Date),
    Año = year(Date),
    Mes = month(Date)
  ) %>%
  filter(Año >= 2018 & Año <= 2024) %>%
  # Agrupar por mes-año para obtener media de rendimiento
  group_by(Año, Mes) %>%
  summarise(
    Rend_media = mean(Rend, na.rm = TRUE),
    Rend1_media = mean(Rend1, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    Fecha = make_date(Año, Mes, 1)
  ) %>%
  drop_na(Rend_media)

# PASO 3: Preparar datos de TALLAS (% individuos > 25mm)
# ============================================================
tallas_2018_24 <-  tallas13_25 %>%
  mutate(
    Date = as.Date(Date),
    Año = year(Date),
    Mes = month(Date)
  ) %>%
  filter(Año >= 2018 & Año <= 2024) %>%
  # Crear categoría de talla (> 25mm o ≤ 25mm)
  mutate(
    Mayor_25mm = ifelse(sizeE > 25, 1, 0)
  ) %>%
  drop_na(sizeE) %>%
  # Agrupar por mes-año
  group_by(Año, Mes) %>%
  summarise(
    Total_ind = n(),
    Ind_Mayor_25 = sum(Mayor_25mm, na.rm = TRUE),
    Pct_Mayor_25 = (Ind_Mayor_25 / Total_ind) * 100,
    .groups = 'drop'
  ) %>%
  mutate(
    Fecha = make_date(Año, Mes, 1)
  ) %>%
  drop_na(Pct_Mayor_25)



# =============================================================================
# OPCIÓN 2: GRÁFICOS CON VARIACIÓN TEMPORAL (bandas por estación)
# =============================================================================
dens_2018_24 <- dens_2018_24 %>% arrange(Fecha)
cpue_2018_24 <- cpue_2018_24 %>% arrange(Fecha)
tallas_2018_24 <- tallas_2018_24 %>% arrange(Fecha)

# =============================================================================
# MODELOS LINEALES — deben ir ANTES de los gráficos
# =============================================================================

modelo_dens <- lm(Densidad_media ~ as.numeric(Fecha), data = dens_2018_24)
modelo_cpue <- lm(Rend_media    ~ as.numeric(Fecha), data = cpue_2018_24)
modelo_tallas <- lm(Pct_Mayor_25 ~ as.numeric(Fecha), data = tallas_2018_24)

# Función para formatear p-values
format_pval <- function(p) {
  if      (p < 0.001) return("< 0.001")
  else if (p < 0.01)  return("< 0.01")
  else if (p < 0.05)  return("< 0.05")
  else                return(paste0("= ", round(p, 3)))
}

# Extraer estadísticos — usando format_pval() para p-values
r2_dens   <- round(summary(modelo_dens)$r.squared, 3)
p_dens    <- format_pval(summary(modelo_dens)$coefficients[2, 4])
coef_dens <- round(coef(modelo_dens)[2], 6)

r2_cpue   <- round(summary(modelo_cpue)$r.squared, 3)
p_cpue    <- format_pval(summary(modelo_cpue)$coefficients[2, 4])
coef_cpue <- round(coef(modelo_cpue)[2], 6)

r2_tallas   <- round(summary(modelo_tallas)$r.squared, 3)
p_tallas    <- format_pval(summary(modelo_tallas)$coefficients[2, 4])
coef_tallas <- round(coef(modelo_tallas)[2], 6)


# GRÁFICO 1
# Calcular error estándar por mes para DENSIDAD
dens_error <- dens1726 %>%
  mutate(Date = as.Date(Date), Año = year(Date), Mes = month(Date)) %>%
  filter(Año >= 2018 & Año <= 2024) %>%
  group_by(Año, Mes) %>%
  reframe(
    Densidad_media = mean(Densidad, na.rm = T),
    Densidad_se = sd(Densidad, na.rm = T) / sqrt(n()),
    Fecha = make_date(Año, Mes, 1)
  ) %>%
  drop_na(Densidad_media)

p1_smooth <- dens_error %>%
  ggplot(aes(x = Fecha, y = Densidad_media)) +
  geom_errorbar(aes(ymin = Densidad_media - Densidad_se, ymax = Densidad_media + Densidad_se),
                color = "black", width = 15, size = 0.5, alpha = 0.6) +
  geom_point(color = "black", fill = "white", size = 1.5, stroke = 1, shape = 21) +
  geom_smooth(method = "gam", color = "red", fill = "red",
              alpha = 0.2, size = 0.5, se = TRUE) +
  annotate("text", x = max(dens_error$Fecha)-100, y = 60,
           label = paste0("R² = ", r2_dens, "\np ", p_dens, "\nslope = ", coef_dens),
           hjust = 1, vjust = 1, size = 3, color = "black", fontface = "italic") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m", expand = c(0,0)) +
  labs(title = "Mean Density", x = "", y = "Density (ind/m2)") +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0),
    plot.subtitle = element_text(size = 9, hjust = 0, color = "gray40"),
    axis.title = element_text(size = 10),
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7),
    axis.ticks.x = element_line(size = 0.2),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )


# GRÁFICO 2
promedio_cpue <- mean(cpue_2018_24$Rend_media, na.rm = TRUE)

cpue_error <- cpue_1726 %>%
  mutate(Date = as.Date(Date), Año = year(Date), Mes = month(Date)) %>%
  filter(Año >= 2018 & Año <= 2024) %>%
  group_by(Año, Mes) %>%
  reframe(
    Rend_media = mean(Rend, na.rm = T),
    Rend_se = sd(Rend, na.rm = T) / sqrt(n()),
    Fecha = make_date(Año, Mes, 1)
  ) %>%
  drop_na(Rend_media)

p2_smooth <- cpue_error %>%
  ggplot(aes(x = Fecha, y = Rend_media)) +
  geom_errorbar(aes(ymin = Rend_media - Rend_se, ymax = Rend_media + Rend_se),
                color = "black", width = 15, size = 0.5, alpha = 0.6) +
  geom_point(color = "black", fill = "white", size = 1.5, stroke = 1, shape = 21) +
  geom_smooth(method = "gam", color = "red", fill = "red",
              alpha = 0.3, size = 1, se = TRUE, level = 0.99) +
  geom_hline(yintercept = 3.5, linetype = "dashed", color = "black", size = 0.8, alpha = 0.7) +
  geom_hline(yintercept = promedio_cpue, linetype = "solid", color = "black", size = 0.8, alpha = 0.7) +
  annotate("text", x = max(cpue_error$Fecha)-100, y = 40,
           label = paste0("R² = ", r2_cpue, "\np ", p_cpue, "\nslope = ", coef_cpue),
           hjust = 1, vjust = 1, size = 3, color = "black", fontface = "italic") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m", expand = c(0,0)) +
  labs(title = "Mean CPUE", x = "", y = "Yield (kg/diver)") +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0),
    plot.subtitle = element_text(size = 9, hjust = 0, color = "gray40"),
    axis.title = element_text(size = 10),
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7),
    axis.ticks.x = element_line(size = 0.2),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p2_smooth)

library(dplyr)
library(ggplot2)

# Trimestre a partir del mes
cpue_error <- cpue_error %>%
  mutate(Season = factor(case_when(
    Mes %in% c(12, 1, 2) ~ "Winter",
    Mes %in% 3:5         ~ "Spring",
    Mes %in% 6:8         ~ "Summer",
    TRUE                 ~ "Autumn"),
    levels = c("Winter", "Spring", "Summer", "Autumn")))

# Colores por trimestre (paleta apta para daltonismo)
cols_q <- c("Q1" = "#0072B2",   # Ene-Mar
            "Q2" = "#009E73",   # Abr-Jun
            "Q3" = "#E69F00",   # Jul-Sep
            "Q4" = "#CC79A7")   # Oct-Dic

p2_smooth <- cpue_error %>%
  ggplot(aes(x = Fecha, y = Rend_media)) +
  geom_errorbar(aes(ymin = Rend_media - Rend_se, ymax = Rend_media + Rend_se,
                    color = Quarter),
                width = 15, linewidth = 0.5, alpha = 0.6) +
  geom_point(aes(fill = Quarter), 
             size = 2, stroke = 0.5, shape = 21) +
  geom_smooth(method = "gam", color = "red", fill = "red",
              alpha = 0.3, linewidth = 1, se = TRUE, level = 0.99) +
  geom_hline(yintercept = 3.5, linetype = "dashed", color = "black", linewidth = 0.8, alpha = 0.7) +
  geom_hline(yintercept = promedio_cpue, linetype = "solid", color = "black", linewidth = 0.8, alpha = 0.7) +
  annotate("text", x = max(cpue_error$Fecha) - 100, y = 40,
           label = paste0("R² = ", r2_cpue, "\np ", p_cpue, "\nslope = ", coef_cpue),
           hjust = 1, vjust = 1, size = 3, color = "black", fontface = "italic") +
  scale_fill_manual(values = cols_q, name = "Quarter",
                    labels = c("Q1", "Q2",
                               "Q3", "Q4")) +
  scale_color_manual(values = cols_q, guide = "none") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m", expand = c(0, 0)) +
  labs(title = "Mean CPUE", x = "", y = "Yield (kg/diver)") +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0),
    axis.title = element_text(size = 10),
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7),
    axis.ticks.x = element_line(linewidth = 0.2),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

print(p2_smooth)

# GRÁFICO 3
p3_smooth <- tallas_2018_24 %>%
  ggplot(aes(x = Fecha, y = Pct_Mayor_25)) +
  geom_boxplot(aes(x = as.factor(format(Fecha, "%Y")), y = Pct_Mayor_25),
               color = "black", fill = "white", alpha = 0.5, width = 0.2) +
  geom_point(aes(x = as.factor(format(Fecha, "%Y")), y = Pct_Mayor_25),
             color = "black", fill = "grey", size = 1.5, stroke = 0.5, shape = 21,
             position = position_jitter(width = 0.1), alpha = 0.5) +
  ylim(0, 100) +
  labs(title = "% Individuals > 25mm", x = "Year", y = "Percentage (%)") +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0),
    plot.subtitle = element_text(size = 9, hjust = 0, color = "gray40"),
    axis.title = element_text(size = 10),
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 9),
    axis.ticks.x = element_line(size = 0.2),
    panel.grid.major.y = element_line(color = "lightgray", size = 0.3),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )


# GRÁFICO 4
figura_smooth <- ggpubr::ggarrange(
  p1_smooth, p2_smooth, 
  nrow = 2, ncol = 1,
  common.legend = FALSE,
  align = "h"
)


figura_smooth_2 <- ggpubr::ggarrange(
  p1_smooth, p2_smooth, 
  nrow = 1, ncol = 2,
  common.legend = FALSE,
  align = "h"
)

print(figura_smooth)
print(figura_smooth_2)


ggsave("~/IEO/SPR_DTrunculus/figs/population_dynamics_2018_2024_3.png",
       plot = figura_smooth, width = 8, height = 6, dpi = 300)
ggsave("~/IEO/SPR_DTrunculus/figs/population_dynamics_2018_2024_4.png",
       plot = figura_smooth_2, width = 8, height = 4, dpi = 300)

