#' @title Indicador Virus
#' @description Indica presencia de virus de riesgo en el microbioma de piel según abundancia relativa y rangos etarios.
#' @param id Identificador del paciente.
#' @param tablas Lista con data frames:
#'   - species_rango_etario: columnas "specie", "rango_etario", "media", "mediana", "q1", "q3".
#'   - abundance_species: columnas "id", "specie", "abundancia_relativa".
#'   - metadata: columnas "id", "edad".
#'   - pacientes: columnas "id", "rango_etario".
#' @return Lista con:
#'   - df_virus: tibble de virus con columnas Specie, AR, Min, Max, Indicador.
#'   - bar_plot: gráfico de barras de presencia de riesgo.
#'   - mensaje: texto con función del virus y recomendaciones.
#' @export

indicador_virus_db <- function(id, tablas) {
  # Dependencias: dplyr, ggplot2

  # 1. Cargar referencia de rangos etarios
  ref <- tablas$species_rango_etario %>%
    rename(
      Specie = specie,
      Rango   = rango_etario,
      Media   = media,
      Min     = q1,
      Max     = q3
    )

  # 2. Cargar abundancias de virus para el paciente
  df <- tablas$abundance_virus %>%
    filter(id == !!id) %>%
    rename(
      Specie = species_virus,
      AR     = abundancia_virus
    )

  # 3. Obtener rango etario real y unir con referencia
  rango_real <- tablas$pacientes %>%
    filter(id == !!id) %>%
    pull(rango_etario)

  df <- df %>%
    inner_join(ref, by = "Specie") %>%
    filter(Rango == rango_real)

  # 4. Calcular indicador de riesgo
  df <- df %>%
    mutate(
      Indicador = ifelse(AR > Media * 5 | AR > 1, "Riesgo", "Aceptable"),
      AR        = round(AR, 4),
      Media     = round(Media, 4),
      Min       = round(Min, 4),
      Max       = round(Media, 4)
    )

  # 5. Preparar datos para el gráfico
  posiciones <- df$Specie
  base_pos   <- tibble(Specie = posiciones, x = seq_along(posiciones))
  presentes <- df %>%
    inner_join(base_pos, by = "Specie") %>%
    filter(Indicador == "Riesgo") %>%
    mutate(xstart = x - 0.3, xend = x + 0.3)

  # 6. Gráfico de presencia de riesgo
  bar_plot <- ggplot() +
    annotate("segment", x = 1, xend = nrow(base_pos), y = 1, yend = 1,
             color = "#4D4D4D", size = 2, alpha = 0.8) +
    geom_segment(data = presentes,
                 aes(x = xstart, xend = xend, y = 1, yend = 1),
                 color = "#FFA500", size = 6, lineend = "round", alpha = 0.7) +
    scale_x_continuous(breaks = base_pos$x,
                       labels = base_pos$Specie,
                       limits = c(0.5, nrow(base_pos) + 0.5)) +
    scale_y_continuous(limits = c(0.99, 1.01)) +
    theme_minimal() +
    theme(
      axis.title   = element_blank(),
      axis.text.y  = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.x  = element_text(size = 8, face = "bold", angle = 45, hjust = 1),
      panel.background = element_rect(fill = "#F9F9F9", color = NA),
      plot.background  = element_rect(fill = "#F9F9F9", color = NA)
    )

  # 7. Mensaje y recomendaciones
  has_beta <- any(grepl("Betapapillomavirus", df$Specie[df$Indicador == "Riesgo"]))
  has_poly <- any(df$Specie[df$Indicador == "Riesgo"] == "Human polyomavirus 5")

  texto_funcion <- if (has_beta) {
    "El 'Betapapillomavirus' puede estar presente en la piel sin síntomas, pero en condiciones de inmunosupresión o exposición prolongada a radiación UV, puede asociarse con lesiones benignas y aumentar el riesgo de cáncer de piel no melanoma al interferir con la reparación del ADN, incrementando así el riesgo de carcinoma de queratinocitos y favoreciendo el crecimiento y propagación de los carcinomas de células basales y escamosas."
  } else {
    ""
  }
  texto_poly <- if (has_poly) {
    "El 'Human Polyomavirus' está relacionado con el carcinoma de células de Merkel, un cáncer de piel agresivo, por su capacidad de integrar su ADN en células huésped, lo que puede causar cambios cancerosos. En personas inmunodeprimidas, el virus puede reactivarse, causando lesiones cutáneas u otras complicaciones. Además, puede alterar el equilibrio del microbioma de la piel, afectando su salud general."
  } else {
    ""
  }
  recomendaciones <- "1) Consultar a un Dermatólogo: Es importante que un profesional de la salud lo evalúe. 2) Monitorear la Piel: evaluar nuevas lesiones, cambios en verrugas existentes o cualquier síntoma inusual. 3) Usar protector solar. 4) Fortalecer el Sistema Inmunológico: dieta balanceada, ejercicio regular y suficiente descanso."

  if (!has_beta && !has_poly) {
    mensaje <- "No se detectaron virus de riesgo según los parámetros definidos."
    dev_virus <- " y no se han detectado virus de riesgo."
  } else {
    mensaje <- paste(
      texto_funcion,
      texto_poly,
      "<br/>",
      "<span style='font-weight:bold;'>Recomendaciones:</span>",
      recomendaciones,
      dev_virus <- " y presenta virus que pueden amenazar la salud de tu piel."
    )
  }

  # 8. Retorno
  list(
    df_virus     = df,
    plotVirus     = bar_plot,
    mensajeVirus = mensaje,
    dev_virus = dev_virus
  )
}


