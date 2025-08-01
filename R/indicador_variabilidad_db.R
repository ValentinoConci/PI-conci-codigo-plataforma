#' @title INDICADOR CANTIDADES Y VARIABILIDAD
#' @description Calcula un índice de variabilidad de microorganismos en la piel de un paciente,
#' determinando su desviación respecto a cuantiles de referencia por rango etario.
#' @param id Cadena o número que identifica al paciente en la base de datos.
#' @param tablas Lista de data frames con las tablas necesarias:
#'   - cantidad_bacterias: data frame con columna "id" y columnas por nivel taxonómico.
#'   - cantidad_rango_etario: data frame con columnas "taxonomia", "rango_etario", "q1", "q3".
#'   - pacientes: data frame con columnas "id" y "rango_etario".
#' @return Lista con elementos:
#'   - df_rango_real: tibble con niveles taxonómicos relevantes.
#'   - bar_plot: gráfico \\code{ggplot2} con el score de variabilidad.
#'   - mensaje_cantidades: texto resumido del estado de variabilidad.
#'   - dev_cantidades: descripción detallada del hallazgo.
#' @export

# Indicador de variabilidad adaptado a estructura de tablas relacionales
indicador_variabilidad_db <- function(id, tablas) {
  # Dependencias: dplyr, ggplot2, stringr
  
  # 1. Obtener conteos por nivel taxonómico para el paciente
  paciente_counts <- tablas$cantidad_bacterias %>%
    filter(id == !!id)
  niveles <- c("domain", "kingdom", "phylum", "class", "orden",
               "family", "genus", "species", "subspecies")
  cantidades <- tibble(
    Taxonomia = niveles,
    Valores_Muestra = as.numeric(paciente_counts[ , niveles])
  )
  
  # 2. Obtener referencia de cuantiles
  Biomarcadores_Cantidades <- tablas$cantidad_rango_etario %>%
    rename(
      Taxonomia = taxonomia,
      Rango      = rango_etario,
      Q1         = q1,
      Q3         = q3
    )
  
  # 3. Merge conteos con referencia
  df_merged <- merge(cantidades, Biomarcadores_Cantidades, by = "Taxonomia")
  
  # 4. Extraer rango etario del paciente
  rango_real <- tablas$pacientes %>%
    filter(id == !!id) %>%
    pull(rango_etario)
  
  # 5. Evaluación en rango real: Bajo/Equilibrado/Alto
  df_rango_real <- df_merged %>%
    filter(Rango == rango_real) %>%
    mutate(
      Valores_Muestra = as.numeric(Valores_Muestra),
      Resultados      = ifelse(Valores_Muestra >= Q1 & Valores_Muestra <= Q3, "Equilibrado",
                               ifelse(Valores_Muestra < Q1, "Bajo", "Alto"))
    )
  
  # 6. Cálculo de score siguiendo la lógica original
  # 6.1. Número de equilibrios y score de diversidad (no usado en output)
  equilibrios       <- df_rango_real[df_rango_real$Resultados == "Equilibrado", ]
  n_equilibrios     <- nrow(equilibrios) + 1
  score_diversidad  <- nrow(equilibrios) / nrow(df_rango_real)
  
  # 6.2. Score normalizado e inverso para cada nivel
  no_equilibrados <- df_rango_real
  no_equilibrados$Score_normalizado <- ifelse(
    no_equilibrados$Valores_Muestra > no_equilibrados$Q3,
    (no_equilibrados$Valores_Muestra - no_equilibrados$Q3) / no_equilibrados$Valores_Muestra,
    ifelse(
      no_equilibrados$Valores_Muestra < no_equilibrados$Q1,
      (no_equilibrados$Q1 - no_equilibrados$Valores_Muestra) / no_equilibrados$Q1,
      0
    )
  )
  no_equilibrados$Score <- 1 - no_equilibrados$Score_normalizado
  
  # 6.3. Score final: promedio de Score sobre todos los niveles
  score_final <- round(sum(no_equilibrados$Score) / nrow(no_equilibrados), 2)
  
  # 7. Gráfico de barra de score
  bar_plot <- ggplot() +
    annotate("segment", x = 0, xend = 1, y = 1, yend = 1,
             color = "#4D4D4D", size = 3, alpha = 0.8) +
    annotate("segment", x = score_final - 0.02, xend = score_final + 0.02,
             y = 1, yend = 1,
             color = "#69B3E7", size = 6, lineend = "round", alpha = 0.7) +
    annotate("text", x = score_final, y = 1.01,
             label = sprintf("%.2f", score_final),
             vjust = -1, size = 5, fontface = "bold") +
    annotate("text", x = 0, y = 0.95, label = "Desequilibrado",
             vjust = 1, size = 5, fontface = "bold") +
    annotate("text", x = 1, y = 0.95, label = "Equilibrado",
             vjust = 1, size = 5, fontface = "bold") +
    scale_x_continuous(breaks = c(0, 1), limits = c(-0.1, 1.1)) +
    ylim(0.9, 1.1) +
    theme_minimal() +
    theme(
      panel.background = element_rect(fill = "#F9F9F9", color = NA),
      plot.background  = element_rect(fill = "#F9F9F9", color = NA),
      axis.title       = element_blank(),
      axis.text.y      = element_blank(),
      axis.ticks.y     = element_blank(),
      axis.text.x      = element_text(face = "bold", size = 12)
    )
  
  # 8. Mensajes según score
  if (score_final >= 0.9) {
    mensaje_cantidades <- "¡La variabilidad de microorganismos detectados en tu piel es óptima según tu rango etario!"
    dev_cantidades     <- "Según tus resultados, tu microbioma se encuentra equilibrado con respecto a la variabilidad de microorganismos "
    res <- "equilibrado"
  } else if (score_final < 0.80) {
    mensaje_cantidades <- "La variabilidad de microorganismos detectados en tu piel es menor a la esperada según tu rango etario."
    dev_cantidades     <- "Según tus resultados, tu microbioma se encuentra desequilibrado con respecto a la variabilidad de microorganismos "
    res <- "desequilibrado"
  } else {
    mensaje_cantidades <- "La variabilidad de microoorganismos detectados en tu piel se encuentra cercana a la esperada según tu rango etario."
    dev_cantidades     <- "Según tus resultados, tu microbioma se encuentra levemente desequilibrado con respecto a la variabilidad de microorganismos "
    res <- "levemente desequilibrado"
  }
  
  # 9. Preparar tabla de salida excluyendo niveles superiores
  df_rango_real <- df_rango_real[-c(1,2), ]
  df_rango_real$Taxonomia <- c("Filos", "Clases", "Órdenes", "Familias", "Géneros", "Especies", "SubEspecies")
  df_table <- df_rango_real[, "Taxonomia", drop = FALSE]
  
  # 10. Retorno de resultados
  list(
    df_rango_real      = df_table,
    bar_plot           = bar_plot,
    mensaje_cantidades = mensaje_cantidades,
    dev_cantidades     = dev_cantidades,
    res                = res
  )
}
