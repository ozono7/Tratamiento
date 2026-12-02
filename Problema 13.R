# ==========================================================================
# Cálculo de Velocidad Ascensional en Decantador Circular
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Determinar Vₐ para evaluar eficiencia
# ==========================================================================


# Datos de entrada  
D <- 25                          # Diámetro (m)  
Q <- 1400                        # Caudal (m³/h)  

# 1. Cálculo del área superficial (A)  
radio <- D / 2  
A <- pi * radio^2                # Área (m²)  

# 2. Velocidad ascensional (Vₐ)  
Va <- Q / A                      # Velocidad (m/h)  
Va_mm_s <- Va * 1000 / 3600      # Conversión a mm/s  

# Resultados  
cat("----------------------------------------\n")  
cat("CÁLCULO DE VELOCIDAD ASCENSIONAL\n")  
cat("----------------------------------------\n")  
cat("Diámetro del decantador (D):", D, "m\n")  
cat("Caudal de entrada (Q):", Q, "m³/h\n")  
cat("Área superficial (A):", round(A, 2), "m²\n\n")  
cat("Velocidad ascensional (Vₐ):\n")  
cat("- En m/h:", round(Va, 4), "m/h\n")  
cat("- En mm/s:", round(Va_mm_s, 2), "mm/s\n")  
cat("----------------------------------------\n")  

# Verificación de estándares  
if (Va_mm_s <= 0.7) {  
  cat("✅ Vₐ dentro del rango típico para decantadores primarios (≤0.7 mm/s)\n")  
} else {  
  cat("⚠️ Vₐ excede el límite recomendado. Riesgo de arrastre de sólidos.\n")  
}  



# Gráfico de relación caudal-velocidad  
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

caudal_range <- seq(1000, 2000, by = 100)  
va_range <- caudal_range / A  

g <- ggplot(data.frame(Caudal = caudal_range, Velocidad = va_range * 1000 / 3600),
            aes(x = Caudal, y = Velocidad)) +
  geom_line(color = "#5E4396", linewidth = 1.25) +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "#E63946", linewidth = 0.9) +
  geom_point(data = data.frame(Caudal = Q, Velocidad = Va_mm_s),
             shape = 21, fill = "#FF6B00", color = "#1A1A1A", size = 3.8, stroke = 0.8) +
  annotate("text", x = 1980, y = 0.67, label = "Límite recomendado (0.70 mm/s)",
           color = "#E63946", fontface = "bold", hjust = 1, size = 3.4) +
  annotate("text", x = Q - 30, y = Va_mm_s + 0.06,
           label = sprintf('paste("Diseño: ", italic(Q) == %s, " m"^3, "/h, ", italic(V)[a] == "%.2f", " mm/s")', Q, Va_mm_s),
           parse = TRUE, color = "#1A1A1A", fontface = "bold", hjust = 1, size = 3.3) +
  labs(
    title = "Relación Caudal-Velocidad Ascensional",
    subtitle = bquote("Decantador circular (" * italic(D) == .(D) ~ "m," ~ italic(A) == .(sprintf("%.1f", A)) ~ "m"^2 * ")"),
    x = expression(bold("Caudal, ") * bolditalic(Q) * bold(" (m"^3 * "/h)")),
    y = expression(bold("Velocidad ascensional, ") * bolditalic(V)[bold("a")] * bold(" (mm/s)"))
  ) +
  tema_publicacion()

print(g)
ggsave("problema_13_velocidad_ascensional.png", plot = g, width = 8, height = 5, dpi = 300, bg = "white")

# --------------------------------------------------------------------------
# Interpretación: Relación Caudal-Velocidad Ascensional
# --------------------------------------------------------------------------
# - Eje X: el caudal de entrada en m³/h (metros cúbicos por hora), de 1000 a 2000 m³/h.
# - Eje Y: la velocidad ascensional en mm/s (milímetros por segundo). Es la velocidad con la que el agua sube dentro del decantador, calculada como caudal entre área superficial (Va = Q / A). La línea roja discontinua marca 0.7 mm/s, el máximo típico recomendado para decantadores primarios.
# - Lo que se aprecia: la velocidad sube en línea recta al aumentar el caudal y cruza la línea roja de 0.7 mm/s alrededor de un caudal de 1240 m³/h. El punto de diseño del problema (Q = 1400 m³/h, D = 25 m) queda por encima de la línea, en unos 0.79 mm/s.
# - Qué significa: con el caudal de diseño actual el decantador trabaja por encima del límite recomendado y hay riesgo de arrastre de sólidos hacia el efluente; para cumplir habría que bajar el caudal o aumentar el área, es decir, construir un decantador de mayor diámetro.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - La velocidad ascensional es el caudal dividido entre el área superficial (Va = Q / A) y se expresa en m/h o en mm/s.
# - El valor típico de referencia para decantadores primarios es 0.7 mm/s o menos.
# - Un gráfico caudal-velocidad muestra de inmediato hasta qué caudal el diseño sigue siendo seguro.
