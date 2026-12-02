# ==========================================================================
# Análisis de Conductividad Eléctrica en Agua de Riego
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Evaluar aptitud agrícola según normativa FAO
# ==========================================================================


# Datos de conductividad (µS/cm)  
conductividad <- c(850, 1200, 650, 1500)  

# 1. Estadísticas descriptivas  
media <- mean(conductividad)  
desviacion <- sd(conductividad)  
rango <- range(conductividad)  

# 2. Clasificación FAO  
clasificar_ce <- function(ce) {  
  ifelse(ce < 700, "Excelente",  
         ifelse(ce < 1500, "Aceptable",  
                ifelse(ce < 3000, "Marginal", "No apta")))  
}  

clasificacion <- sapply(conductividad, clasificar_ce)  

# 3. Resultados  
cat("----------------------------------------\n")  
cat("INFORME TÉCNICO - CALIDAD DE AGUA DE RIEGO\n")  
cat("----------------------------------------\n")  
cat("Fecha de análisis:", format(Sys.Date(), "%d/%m/%Y"), "\n\n")  
cat("Estadísticas descriptivas:\n")  
cat("- Media:", round(media, 1), "µS/cm\n")  
cat("- Desviación estándar:", round(desviacion, 1), "µS/cm\n")  
cat("- Rango:", paste(rango, collapse = " a "), "µS/cm\n\n")  
cat("Clasificación FAO por muestra:\n")  
for (i in 1:length(conductividad)) {  
  cat("Muestra", i, "(", conductividad[i], "µS/cm):", clasificacion[i], "\n")  
}  
cat("----------------------------------------\n")  

# 4. Gráfico  
library(ggplot2)  

tema_publicacion <- function(base_size = 12) {
  theme_classic(base_size = base_size) +
    theme(
      plot.background     = element_rect(fill = "white", color = NA),
      panel.background    = element_rect(fill = "white", color = "#1A1A1A", linewidth = 0.7),
      panel.grid.major    = element_line(color = "gray84", linetype = "dotted", linewidth = 0.45),
      panel.grid.minor    = element_blank(),
      axis.line           = element_blank(),
      axis.ticks          = element_line(color = "#1A1A1A", linewidth = 0.5),
      axis.text           = element_text(color = "#1A1A1A", size = base_size - 1.5),
      axis.title          = element_text(color = "#1A1A1A", face = "bold", size = base_size - 0.5),
      plot.title          = element_text(color = "#1A1A1A", face = "bold", size = base_size + 1.5,
                                         hjust = 0.5, margin = margin(b = 4)),
      plot.subtitle       = element_text(color = "#4A4A4A", size = base_size - 1.5,
                                         hjust = 0.5, margin = margin(b = 10)),
      plot.title.position = "plot",
      legend.background   = element_rect(fill = "white", color = NA),
      legend.key          = element_rect(fill = "white", color = NA),
      legend.title        = element_text(color = "#1A1A1A", face = "bold", size = base_size - 1.5),
      legend.text         = element_text(color = "#1A1A1A", size = base_size - 2),
      legend.position     = "top",
      plot.margin         = margin(12, 16, 12, 12)
    )
}

datos_ce <- data.frame(
  Muestra = factor(paste("Muestra", 1:4), levels = paste("Muestra", 1:4)),
  CE = conductividad,
  Clasificacion = factor(clasificacion, levels = c("Excelente", "Aceptable", "Marginal", "No apta"))
)

grafico_conductividad <- ggplot(datos_ce, aes(x = Muestra, y = CE, fill = Clasificacion)) +
  geom_col(color = "#1A1A1A", width = 0.56, linewidth = 0.6) +
  geom_hline(yintercept = 700, linetype = "dashed", color = "#5E4396", linewidth = 0.75) +
  geom_hline(yintercept = 1500, linetype = "dashed", color = "#FF6B00", linewidth = 0.75) +
  geom_hline(yintercept = 3000, linetype = "dashed", color = "#E63946", linewidth = 0.75) +
  annotate("text", x = 4.38, y = 785, label = "700 (Excelente)",
           color = "#5E4396", fontface = "bold", hjust = 0, size = 3.2) +
  annotate("text", x = 4.38, y = 1585, label = "1500 (Aceptable)",
           color = "#FF6B00", fontface = "bold", hjust = 0, size = 3.2) +
  annotate("text", x = 4.38, y = 3085, label = "3000 (Marginal)",
           color = "#E63946", fontface = "bold", hjust = 0, size = 3.2) +
  geom_text(aes(label = sprintf("%.0f", CE)), vjust = -0.45,
            color = "#1A1A1A", fontface = "bold", size = 3.5) +
  scale_fill_manual(
    values = c("Excelente" = "#90EE90",
               "Aceptable" = "#8E7CC3",
               "Marginal"  = "#FF6B00",
               "No apta"   = "#E63946"),
    drop = TRUE
  ) +
  scale_x_discrete(expand = expansion(add = c(0.6, 1.35))) +
  scale_y_continuous(limits = c(0, 3350), breaks = seq(0, 3000, by = 500),
                     expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Clasificación de Agua de Riego por Conductividad Eléctrica",
    subtitle = bquote("Criterios FAO | Media =" ~ .(sprintf("%.1f", media)) ~ mu * "S/cm |" ~ italic(s) == .(sprintf("%.1f", desviacion)) ~ mu * "S/cm"),
    x = NULL,
    y = expression(bold("Conductividad eléctrica (" * mu * "S/cm)")),
    fill = "Calidad FAO"
  ) +
  tema_publicacion()

print(grafico_conductividad)
ggsave("problema_06_conductividad.png", plot = grafico_conductividad, width = 8, height = 5, dpi = 300, bg = "white")

# --------------------------------------------------------------------------
# Interpretación: Clasificación de Agua de Riego por Conductividad
# --------------------------------------------------------------------------
# - Eje X: las cuatro muestras de agua (Muestra 1 a Muestra 4). Es una categoría, no una cantidad medida, por eso no tiene unidades.
# - Eje Y: la conductividad eléctrica en µS/cm (microsiemens por centímetro). La conductividad mide qué tan bien conduce el agua la corriente eléctrica, y sube cuando hay más sales disueltas. Las líneas discontinuas en 700, 1500 y 3000 µS/cm marcan los límites de clasificación de la FAO, y el color de cada barra indica su categoría.
# - Lo que se aprecia: la Muestra 1 (850 µS/cm) y la Muestra 2 (1200 µS/cm) caen en la categoría Aceptable, la Muestra 3 (650 µS/cm) es Excelente y la Muestra 4 (1500 µS/cm) queda justo sobre el límite de 1500 y se clasifica como Marginal.
# - Qué significa: tres de las cuatro muestras sirven para riego, pero la Muestra 4 está en el límite y su uso sería marginal: a mayor conductividad, mayor salinidad y mayor riesgo para los cultivos y el suelo.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - La conductividad eléctrica (µS/cm) es un indicador rápido de la salinidad del agua de riego.
# - La FAO clasifica el agua en Excelente (menos de 700), Aceptable (menos de 1500), Marginal (menos de 3000) y No apta (3000 µS/cm o más).
# - Un valor justo en un límite cambia de categoría, por eso conviene mirar el número y no solo el color de la barra.
