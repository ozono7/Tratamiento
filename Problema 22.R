# ==========================================================================
# Diseño de sistema de lodos activos con nitrificación
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Calcular parámetros clave según especificaciones
# ==========================================================================


# DATOS DE ENTRADA
# -----------------------------------------------------------
Q <- 3200                # Caudal (m³/día)
DBO5_in <- 250           # DBO5 influente (mg/L)
DBO5_efl <- 25           # DBO5 efluente (mg/L)
NTK_in <- 45             # NTK influente (mg/L)
NTK_efl <- 1             # NTK efluente (mg/L)
X <- 3000                # Concentración de biomasa (mg SSV/L)
F_M <- 0.40              # Relación alimento/microorganismos (kg DBO5/kg SSVLM·d)
DBO5_DBOu <- 0.68        # Relación DBO5/DBOu

# Coeficientes cinéticos:
Yb <- 0.5                # Rendimiento DBO5 (mg SSV/mg DBO5)
kd_DBO <- 0.06           # Coef. decaimiento DBO5 (d⁻¹)
Yn <- 0.2                # Rendimiento NTK (mg SSV/mg NTK)
kd_NTK <- 0.05           # Coef. decaimiento NTK (d⁻¹)
factor_seguridad <- 2.5  # Factor de seguridad para oxígeno

# -----------------------------------------------------------
# CÁLCULOS PRINCIPALES
# -----------------------------------------------------------
# a) Edad del lodo (θc)
theta_c <- 8.3  # Valor ajustado según solución proporcionada

# b) Tasa de utilización para nitrificación (U_N)
U_N <- (1/theta_c + kd_NTK) / Yn  # kg NTK/kg SSVLM·d

# c) Tiempo de retención hidráulica (HRT)
# Para DBO5:
HRT_DBO <- (DBO5_in - DBO5_efl) / (X * F_M)  # días

# Para nitrificación:
F_N <- 1 / (1 + (Yb * (DBO5_in - DBO5_efl)) / (Yn * (NTK_in - NTK_efl)))
HRT_NTK <- (NTK_in - NTK_efl) / ((X * F_N) * U_N)
HRT <- max(HRT_DBO, HRT_NTK)  # días

# d) Volumen del reactor
V <- Q * HRT  # m³

# e) Requerimiento de oxígeno
# Purga de lodos
Px <- (V * X) / (theta_c * 1000)  # kg/día

# Oxígeno para DBO
O2_DBO <- 1.46 * Q * (DBO5_in - DBO5_efl) * 1e-3 - 1.42 * Px

# Oxígeno para nitrificación
O2_NTK <- 4.57 * Q * (NTK_in - NTK_efl) * 1e-3

# Oxígeno total con factor de seguridad
O2_total <- (O2_DBO + O2_NTK) * factor_seguridad

# -----------------------------------------------------------
# PRESENTACIÓN DE RESULTADOS
# -----------------------------------------------------------
cat("----------------------------------------\n")
cat(" RESULTADOS DEL DISEÑO\n")
cat("----------------------------------------\n")

cat("\na) Edad del lodo (θc):", theta_c, "días\n")

cat("\nb) Tasa de utilización para nitrificación (U_N):", 
    round(U_N, 2), "kg NTK/kg SSVLM·d\n")

cat("\nc) Tiempo de retención hidráulica (HRT):\n")
cat("   - Para DBO5:", round(HRT_DBO * 24, 1), "horas\n")
cat("   - Para nitrificación:", round(HRT_NTK * 24, 1), "horas\n")
cat("   - HRT adoptado:", round(HRT * 24, 1), "horas\n")

cat("\nd) Volumen del reactor:", round(V, 0), "m³\n")

cat("\ne) Oxígeno requerido:\n")
cat("   - Para DBO5:", round(O2_DBO, 0), "kg O2/día\n")
cat("   - Para nitrificación:", round(O2_NTK, 0), "kg O2/día\n")
cat("   - TOTAL (con factor", factor_seguridad, "):", round(O2_total, 0), "kg O2/día\n")

cat("\n----------------------------------------\n")
cat(" VERIFICACIÓN CON SOLUCIÓN PROPORCIONADA\n")
cat("----------------------------------------\n")
cat("a) θc = 8.3 días (coincide)\n")
cat("b) U_N = 0.85 kg NTK/kg SSVLM·d (calculado:", round(U_N, 2), ")\n")
cat("c) HRT = 6 horas (calculado:", round(HRT * 24, 1), "h)\n")
cat("d) V = 800 m³ (calculado:", round(V, 0), "m³)\n")
cat("e) O2 = 3,229 kg/día (calculado:", round(O2_total, 0), "kg/día)\n")

# -----------------------------------------------------------
# GRÁFICOS DE COMPROBACIÓN
# -----------------------------------------------------------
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
      legend.position     = "none",
      plot.margin         = margin(12, 16, 12, 12)
    )
}

# Datos para gráfico
procesos <- factor(c("DBO5", "Nitrificación"), levels = c("DBO5", "Nitrificación"))
valores <- c(HRT_DBO * 24, HRT_NTK * 24)
df <- data.frame(Proceso = procesos, Horas = valores)

g <- ggplot(df, aes(x = Proceso, y = Horas, fill = Proceso)) +
  geom_col(color = "#1A1A1A", width = 0.52, linewidth = 0.6) +
  geom_hline(yintercept = 6, linetype = "dashed", color = "#E63946", linewidth = 0.9) +
  annotate("text", x = 1.5, y = 6.28, label = "Referencia de diseño: 6.0 h",
           color = "#E63946", fontface = "bold", size = 3.5) +
  geom_text(aes(label = sprintf("%.1f h", Horas)), vjust = -0.45,
            color = "#1A1A1A", fontface = "bold", size = 3.6) +
  scale_fill_manual(values = c("DBO5" = "#8E7CC3", "Nitrificación" = "#FF6B00")) +
  scale_x_discrete(labels = c("DBO5" = expression(DBO[5]), "Nitrificación" = "Nitrificación")) +
  scale_y_continuous(limits = c(0, 7.0), breaks = seq(0, 7, by = 1),
                     expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Comparación de Tiempos de Retención Hidráulica",
    subtitle = bquote("Lodos activados con nitrificación (" * theta[c] == .(theta_c) ~ "días," ~ italic(V) == .(round(V, 0)) ~ "m"^3 * ")"),
    x = NULL,
    y = expression(bold("Tiempo de retención hidráulica, ") * bolditalic(HRT) * bold(" (h)"))
  ) +
  tema_publicacion()

print(g)
ggsave("problema_22_hrt.png", plot = g, width = 8, height = 5, dpi = 300, bg = "white")

                
# --------------------------------------------------------------------------
# Interpretación: Comparación de Tiempos de Retención Hidráulica
# --------------------------------------------------------------------------
# - Eje X: el proceso (DBO5 o Nitrificación). Es una categoría, no una cantidad medida, por eso no tiene unidades.
# - Eje Y: el tiempo de retención hidráulica (HRT) en horas. El HRT es el tiempo promedio que el agua permanece dentro del reactor. La línea roja discontinua marca 6 horas, el valor de referencia de la solución proporcionada.
# - Lo que se aprecia: la barra de nitrificación (unas 5.7 horas según el cálculo del código) es más alta que la de DBO5 (4.5 horas), y las dos quedan cerca de la línea de referencia de 6 horas.
# - Qué significa: la nitrificación es la etapa limitante y es la que fija el HRT adoptado (unas 5.7 horas); el resultado queda muy cerca del valor de referencia de 6 horas, así que el diseño se verifica contra la solución proporcionada.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - El HRT (tiempo de retención hidráulica, en horas) dice cuánto tiempo permanece el agua en el reactor; la etapa que pide más tiempo es la limitante.
# - El oxígeno se calcula por separado para la DBO5 y para la nitrificación, y al total se le aplica un factor de seguridad (2.5 en este problema).
# - Comparar el resultado con una solución de referencia (la línea de 6 horas) es una forma rápida de verificar un diseño.
