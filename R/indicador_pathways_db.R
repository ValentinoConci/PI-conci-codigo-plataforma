#’ @title Indicador Vías Metabólicas  
#’ @description Compara las medias de vías “Aging-related” y “Anti-Aging-related”  
#’   de un paciente vs referencia (>55a) y etiqueta su estado.  
#’ @param id Identificador del paciente (mismo formato que en tablas$pacientes$id).  
#’ @param tablas Lista de data.frames con al menos:  
#’   - pathways_values (cols: id, pathway, valor_via)  
#’   - pathways_description (cols: pathway, clasificacion)  
#’   - pathways_rango_etario (cols: pathway, rango_etario, media)  
#’   - pacientes (cols: id, rango_etario)  
#’ @return Lista con dos elementos:  
#’   - ageing_related: data.frame con Clasificación, Paciente, Referencia, Estado  
#’   - antiaging_related: idem para “Anti-Aging”  
#’ @import dplyr tibble  
#’ @export

indicador_pathways_db <- function(id, tablas) {
  library(dplyr)
  library(tibble)
  
  # 1. Unir todas las vías con descripción y metadatos
  df_all <- tablas$pathways_values %>%
    left_join(tablas$pathways_description, by = "pathway") %>%
    left_join(tablas$pacientes %>% select(id, rango_etario), by = "id")
  
  # 2. Definición de grupos
  aging_related      <- c("inflamacion", "NAD_consumo", "oxidacion_glicosilacion")
  anti_aging_related <- c("anti_aging", "biosintesis", "anti_oxidation")
  
  # 3. Medias paciente vs. >55
  pcm <- df_all %>%
    filter(id == !!id) %>%
    group_by(clasificacion) %>%
    summarise(patient_mean = mean(valor_via, na.rm = TRUE), .groups = "drop")
  gcm <- tablas$pathways_rango_etario %>%
    filter(rango_etario == ">55") %>%
    left_join(tablas$pathways_description %>% select(pathway, clasificacion), by = "pathway") %>%
    group_by(clasificacion) %>%
    summarise(global_mean = mean(media, na.rm = TRUE), .groups = "drop")
  
  # 4. Data frame combinado y estado
  report_df <- tibble(clasificacion = c(aging_related, anti_aging_related)) %>%
    left_join(pcm, by = "clasificacion") %>%
    left_join(gcm, by = "clasificacion") %>%
    mutate(
      patient_mean = replace_na(patient_mean, 0),
      global_mean  = replace_na(global_mean,  0),
      Estado = case_when(
        clasificacion %in% aging_related  & patient_mean < global_mean ~ "Equilibrado",
        clasificacion %in% aging_related  & patient_mean >= global_mean ~ "Alto",
        clasificacion %in% anti_aging_related & patient_mean >  global_mean ~ "Equilibrado",
        clasificacion %in% anti_aging_related & patient_mean <= global_mean ~ "Bajo",
        TRUE ~ NA_character_
      )
    )
  
  # 5. Tablas por grupo
  df_ageing    <- report_df %>% filter(clasificacion %in% aging_related) %>%
    select(Clasificación = clasificacion, Paciente = patient_mean, Referencia = global_mean, Estado)
  df_antiaging <- report_df %>% filter(clasificacion %in% anti_aging_related) %>%
    select(Clasificación = clasificacion, Paciente = patient_mean, Referencia = global_mean, Estado)
  
  # 6. Recomendaciones solo para Aging-related en ALTO
  message_NAD <- if (any(df_ageing$Clasificación == "NAD_consumo" & df_ageing$Estado == "Alto")) {
    "Se detectó un aumento en el consumo de NAD, lo que puede comprometer funciones clave de la piel como la reparación celular, la respuesta inflamatoria, el envejecimiento prematuro y la protección frente a agresores externos."
  } else ""
  
  message_inflamacion <- if (any(df_ageing$Clasificación == "inflamacion" & df_ageing$Estado == "Alto")) {
    "Se detectó un aumento de vías asociadas a procesos inflamatorios, lo que puede comprometer la función de la barrera cutánea, aumentar la sensibilidad de la piel y el envejecimiento prematuro y favorecer afecciones como acné, rosácea o dermatitis."
  } else ""
  
  message_oxidacion <- if (any(df_ageing$Clasificación == "oxidacion_glicosilacion" & df_ageing$Estado == "Alto")) {
    "Se detectó un aumento de vías relacionadas con la oxidación y glicación, que pueden acelerar el envejecimiento de la piel, dañar fibras estructurales como el colágeno y reducir su firmeza y elasticidad. También pueden generar manchas, arrugas y pérdida de luminosidad."
  } else ""
  
  mensaje_ageing <- paste(
    Filter(nzchar, c(message_NAD, message_inflamacion, message_oxidacion)),
    collapse = "\n\n"
  )
  if (!nzchar(mensaje_ageing)) {
    mensaje_ageing <- "Los valores de tus vías metabólicas relacionadas con el envejecimiento celular se encuentran dentro de lo esperado."
  }
  
  
  # 7. Recomendaciones solo para Anti Aging en BAJO
  message_biosintesis <- if (
    any(df_antiaging$Clasificación == "biosintesis" & df_antiaging$Estado == "Bajo")
  ) {
    "Se detectó una disminución en vías vinculadas a la biosíntesis celular, esenciales para el metabolismo energético, reparación del ADN y producción de estructuras cutáneas. Es necesario aumentar su activación para reforzar estos procesos y mantener una piel saludable y robusta."
  } else ""
  
  message_anti_aging <- if (
    any(df_antiaging$Clasificación == "anti_aging" & df_antiaging$Estado == "Bajo")
  ) {
    "Se detectaron vías reducidas vinculadas a la longevidad celular. Es clave activar estos procesos para prevenir el envejecimiento cutáneo prematuro, preservar la integridad celular y mantener una piel saludable."
  } else ""
  
  message_anti_oxidation <- if (
    any(df_antiaging$Clasificación == "anti_oxidation" & df_antiaging$Estado == "Bajo")
  ) {
    "Se detectó una disminución de las vías que actúan en la defensa antioxidante celular, lo que aumenta la peroxidación lipídica y puede perjudicar la función de la barrera cutánea."
  } else ""
  
  mensaje_antiaging <- paste(
    Filter(nzchar, c(message_biosintesis, message_anti_aging, message_anti_oxidation)),
    collapse = "\n\n"
  )
  
  # — Si quedó vacío, texto por defecto —
  if (!nzchar(mensaje_antiaging)) {
    mensaje_antiaging <- "Los valores de tus vías metabólicas relacionadas con el Anti Aging se encuentran dentro de lo esperado."
  }
  
  
  # 7. Retorno
  list(
    ageing_related    = df_ageing,
    antiaging_related = df_antiaging,
    mensaje_ageing    = mensaje_ageing,
    mensaje_antiaging = mensaje_antiaging
  )
}



