# ==========================================================================
# Análisis de Turbidez en Agua Potable
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Estadísticas básicas y cumplimiento de normativas
# ==========================================================================


# Datos de turbidez (NTU)  
turbidez <- c(0.85, 0.92, 0.88)  

# Cálculos estadísticos  
promedio <- mean(turbidez)  
desviacion <- sd(turbidez)  
coef_variacion <- (desviacion / promedio) * 100  # %  

# Cumplimiento de normativas  
cumple_oms <- promedio < 1.0  
cumple_cv <- coef_variacion < 5  

# Resultados  
cat("----------------------------------------\n")  
cat("Resultados del Análisis de Turbidez:\n")  
cat("----------------------------------------\n")  
cat("Turbidez promedio:", round(promedio, 2), "NTU\n")  
cat("Desviación estándar:", round(desviacion, 3), "NTU\n")  
cat("Coeficiente de variación (CV):", round(coef_variacion, 1), "%\n")  
cat("----------------------------------------\n")  
cat("¿Cumple con el límite de la OMS (<1.0 NTU)?:", ifelse(cumple_oms, "SÍ", "NO"), "\n")  
cat("¿Precisión aceptable (CV < 5%)?:", ifelse(cumple_cv, "SÍ", "NO"), "\n")  
cat("----------------------------------------\n")  

# Gráfico de barras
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

datos_turbidez <- data.frame(
  Réplica = factor(c("Réplica 1", "Réplica 2", "Réplica 3"),
                   levels = c("Réplica 1", "Réplica 2", "Réplica 3")),
  Turbidez = turbidez
)

grafico_turbidez <- ggplot(datos_turbidez, aes(x = Réplica, y = Turbidez)) +
  geom_col(fill = "#8E7CC3", color = "#1A1A1A", width = 0.55, linewidth = 0.6) +
  geom_hline(yintercept = 1.0, linetype = "dashed", color = "#E63946", linewidth = 0.9) +
  annotate("text", x = 3.38, y = 1.045, label = "Límite OMS (1.0 NTU)",
           color = "#E63946", fontface = "bold", hjust = 1, size = 3.5) +
  geom_text(aes(label = sprintf("%.2f", Turbidez)), vjust = -0.5,
            color = "#1A1A1A", fontface = "bold", size = 3.6) +
  scale_y_continuous(limits = c(0, 1.18), breaks = seq(0, 1.2, by = 0.2),
                     expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Mediciones de Turbidez en Agua Potable",
    subtitle = bquote("Media =" ~ .(sprintf("%.2f", promedio)) ~ "NTU |" ~ italic(s) == .(sprintf("%.3f", desviacion)) ~ "NTU |" ~ italic(CV) == .(sprintf("%.1f", coef_variacion)) * "%"),
    x = NULL,
    y = "Turbidez (NTU)"
  ) +
  tema_publicacion()

print(grafico_turbidez)
ggsave("problema_05_turbidez.png", plot = grafico_turbidez, width = 8, height = 5, dpi = 300, bg = "white")

# --------------------------------------------------------------------------
# Interpretación: Mediciones de Turbidez
# --------------------------------------------------------------------------
# - Eje X: las tres réplicas de la muestra (Réplica 1, Réplica 2 y Réplica 3). Es una categoría, no una cantidad medida, por eso no tiene unidades.
# - Eje Y: la turbidez en NTU (unidades nefelométricas de turbidez). La línea roja discontinua marca el límite de la OMS de 1.0 NTU y los números escritos sobre cada barra son el valor medido en esa réplica.
# - Lo que se aprecia: las tres barras están muy juntas, entre 0.85 y 0.92 NTU, y las tres quedan por debajo de la línea roja de 1.0 NTU.
# - Qué significa: el agua cumple el límite de la OMS (menos de 1.0 NTU) y las tres mediciones son muy parecidas entre sí, lo que indica buena precisión: el coeficiente de variación que calcula el script queda por debajo del 5 % aceptado.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - La turbidez se mide en NTU y el límite de la OMS para agua potable es 1.0 NTU.
# - Repetir la medición (réplicas) permite comprobar la precisión: si los valores son parecidos, la medición es confiable.
# - Un gráfico de barras con una línea de referencia deja ver de un vistazo si se cumple o no la norma.
