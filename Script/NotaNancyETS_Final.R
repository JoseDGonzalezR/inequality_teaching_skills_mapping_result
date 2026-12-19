################################################################################
#                ANALISIS RESULTADOS - DOCUMENTO CEDE ETS                      #
#                               UNIANDES                                       #
# 01/05/2026  - 15/12/2026                                                     #
#Nancy Palacios Mena                                                           #
#José David González Ramírez                                                   #
#                                                                              #
################################################################################


#Limpiamos ambiente


rm(list = ls(all.names = TRUE))


#Cargamos paquetes necesarios

require("pacman")

p_load(this.path,
       skimr, 
       fixest, 
       dplyr, 
       readxl,
       profileR,
       factoextra,
       ggplot2, 
       modelsummary,
       patchwork,
       tidyr, 
       knitr, 
       psych, 
       corrplot, 
       openxlsx, 
       ggplot2,
       gt,
       webshot2,
       flextable,
       officer,
       lmtest,
       sandwich,
       purrr,
       cluster
       )

#Establecemos directorio de trabajo.

ruta_datos <- this.path::here()

#Cargamos la base

df <- readxl::read_excel(file.path("../stores/Abril28BaseCompleta.xlsx"))

# Establecemos la primera fila del archivo como nombres de variables

colnames(df) <- df[1,]

#Eliminamos fila 1, que contenía los nombres:

df <- df[-1, ]


##### LIMPIEZA PEQUEÑA ######

#Verificamos missing values

colSums(is.na(df))

# institucion_e                                     sexo_e 
# 0                                          1 
# grado_e                             cod_estudiante 
# 0                                          0 
# Llave_estudiantes                               Llave_profes 
# 0                                          0 
# 18_criterio1                              18_criterio_2 
# 0                                          0 
# 18_criterio3                             18_afirmacionA 
# 0                                          0 
# 18_afirmacionB                             18_afirmacionC 
# 0                                          0 
# 18_afirmacionD                               22_criterio1 
# 0                                          0 
# 22_criterio2                               22_criterio3 
# 0                                          0 
# 22_criterio4                               22_criterio5 
# 0                                          0 
# 23_criterio1                               23_criterio2 
# 0                                          0 
# 23_criterio3                               23_criterio4 
# 0                                          0 
# 7_9_criterio1                              7_9_criterio2 
# 0                                          0 
# 7_9_criterio3                            14_16_criterio1 
# 0                                          0 
# 14_16_criterio2                            14_16_criterio3 
# 0                                          0 
# G1_criterio1                               G1_criterio2 
# 0                                          0 
# G1_criterio3                               G1_criterio4 
# 0                                          0 
# edad_d_e                                 genero_d_e 
# 0                                          0 
# experiencia_d_e                     tiempo_institucion_d_e 
# 0                                          0 
# escolaridad_d_e                     Titulo_profesional_d_e 
# 0                                          0 
# participación_cursos_pedagogía_d_e participación_cursos_pedagogía_detalle_d_e 
# 0                                          0 
# edad_d_s                                 genero_d_s 
# 0                                          0 
# experiencia_d_s                     tiempo_institución_d_s 
# 0                                          0 
# escolaridad_d_s                     Titulo_profesional_d_s 
# 0                                          0 
# participación_cursos_pedagogía_d_s participación_cursos_pedagogía_detalle_d_s 
# 0                                          0


#Solamente hay un estudiante sin sexo. Procedemos a eliminar esta observación

df <- df %>%
  filter(!is.na(sexo_e))

#En varias observaciones aparecen valores de "ERROR" en algunos desempeños.
#De acuerdo con Nancy, debemos reemplazar dichos valores por 0. Procedemos.

df <- df %>%
  mutate(`7_9_criterio1` = if_else(`7_9_criterio1` == "ERROR", "0", `7_9_criterio1`)) %>%
  mutate(`7_9_criterio2` = if_else(`7_9_criterio2` == "ERROR", "0", `7_9_criterio2`)) %>%
  mutate(`7_9_criterio3` = if_else(`7_9_criterio3` == "ERROR", "0", `7_9_criterio3`)) %>%
  mutate(`14_16_criterio1` = if_else(`14_16_criterio1` == "ERROR", "0", `14_16_criterio1`)) %>%
  mutate(`14_16_criterio2` = if_else(`14_16_criterio2` == "ERROR", "0", `14_16_criterio2`)) %>%
  mutate(`14_16_criterio3` = if_else(`14_16_criterio3` == "ERROR", "0", `14_16_criterio3`)) %>%
  mutate(`G1_criterio1` = if_else(`G1_criterio1` == "ERROR", "0", `G1_criterio1`)) %>%
  mutate(`G1_criterio2` = if_else(`G1_criterio2` == "ERROR", "0", `G1_criterio2`)) %>%
  mutate(`G1_criterio3` = if_else(`G1_criterio3` == "ERROR", "0", `G1_criterio3`)) %>%
  mutate(`G1_criterio4` = if_else(`G1_criterio4` == "ERROR", "0", `G1_criterio4`))

#Convertimos a tipo numérico las variables de desempeños, 
#edad, experiencia y tiempo en la institución del docente

df <- df %>%
  mutate(edad_d_e = as.numeric(edad_d_e)) %>%
  mutate(experiencia_d_e = as.numeric(experiencia_d_e)) %>%
  mutate(tiempo_institucion_d_e = as.numeric(tiempo_institucion_d_e)) %>%
  mutate(edad_d_s = as.numeric(edad_d_s)) %>%
  mutate(tiempo_institucion_d_s = as.numeric(tiempo_institucion_d_s)) %>%
  mutate(experiencia_d_s = as.numeric(experiencia_d_s)) %>%
  mutate(`18_criterio1` = as.numeric(`18_criterio1`)) %>%
  mutate(`18_criterio_2` = as.numeric(`18_criterio_2`)) %>%
  mutate(`18_criterio3` = as.numeric(`18_criterio3`)) %>%
  mutate(`18_afirmacionA` = as.numeric(`18_afirmacionA`)) %>%
  mutate(`18_afirmacionB` = as.numeric(`18_afirmacionB`)) %>%
  mutate(`18_afirmacionC` = as.numeric(`18_afirmacionC`)) %>%
  mutate(`18_afirmacionD` = as.numeric(`18_afirmacionD`)) %>%  
  mutate(`22_criterio1` = as.numeric(`22_criterio1`)) %>%
  mutate(`22_criterio2` = as.numeric(`22_criterio2`)) %>%
  mutate(`22_criterio3` = as.numeric(`22_criterio3`)) %>%
  mutate(`22_criterio4` = as.numeric(`22_criterio4`)) %>%
  mutate(`22_criterio5` = as.numeric(`22_criterio5`)) %>%
  mutate(`23_criterio1` = as.numeric(`23_criterio1`)) %>%
  mutate(`23_criterio2` = as.numeric(`23_criterio2`)) %>%
  mutate(`23_criterio3` = as.numeric(`23_criterio3`)) %>%
  mutate(`23_criterio4` = as.numeric(`23_criterio4`)) %>%
  mutate(`7_9_criterio1` = as.numeric(`7_9_criterio1`)) %>%
  mutate(`7_9_criterio2` = as.numeric(`7_9_criterio2`)) %>%
  mutate(`7_9_criterio3` = as.numeric(`7_9_criterio3`)) %>%
  mutate(`14_16_criterio1` = as.numeric(`14_16_criterio1`)) %>%
  mutate(`14_16_criterio2` = as.numeric(`14_16_criterio2`)) %>%
  mutate(`14_16_criterio3` = as.numeric(`14_16_criterio3`)) %>%
  mutate(`G1_criterio1` = as.numeric(`G1_criterio1`)) %>%
  mutate(`G1_criterio2` = as.numeric(`G1_criterio2`)) %>%
  mutate(`G1_criterio3` = as.numeric(`G1_criterio3`)) %>%
  mutate(`G1_criterio4` = as.numeric(`G1_criterio4`))

# Variables de preguntas. Se ignoran las afirmaciones Likert de la pregunta 18.
preguntas <- c(
  "18_criterio1",
  "18_criterio_2",
  "18_criterio3",
  "22_criterio1",
  "22_criterio2",
  "22_criterio3",
  "22_criterio4",
  "22_criterio5",
  "23_criterio1",
  "23_criterio2",
  "23_criterio3",
  "23_criterio4",
  "7_9_criterio1",
  "7_9_criterio2",
  "7_9_criterio3",
  "14_16_criterio1",
  "14_16_criterio2",
  "14_16_criterio3",
  "G1_criterio1",
  "G1_criterio2",
  "G1_criterio3",
  "G1_criterio4"
)

#Corregimos la edad de la docente 9 de la institución IB, quien tiene 51 años, no 15

df <- df %>%
  mutate(edad_d_e = if_else(Llave_profes == "IB-9", 51, edad_d_e)) %>%
  mutate(edad_d_s = if_else(Llave_profes == "IB-9", 51, edad_d_s)) %>%
  mutate(edad_d_e = if_else(Llave_profes == "IB-8", 51, edad_d_e)) %>%
  mutate(edad_d_s = if_else(Llave_profes == "IB-8", 51, edad_d_s))

#Creamos la variable escuela_normal, para identificar escuelas normales de no
#normales.

df <- df %>%
  mutate(
    escuela_normal = case_when(
      institucion_e %in% c("IS","IB","IGU") ~ "Normal",
      institucion_e %in% c("IT","IA","IR","IGI") ~ "No normal",
      TRUE ~ NA_character_
    )
  )


#Validamos que ningún estudiante tenga NA en todas las preguntas. De ser así,
#lo eliminamos

# Contar estudiantes con 0 en todas las respuestas

n_ceros_totales <- df %>%
  select(all_of(preguntas)) %>%
  mutate(
    todo_cero = rowSums(across(everything(), ~.x == 0)) == length(preguntas)
  ) %>%
  summarise(
    estudiantes = sum(todo_cero)
  )

n_ceros_totales

# A tibble: 1 × 1
# estudiantes
# <int>
#   1          19

#Eliminamos

df <- df %>%
  mutate(
    todo_cero = rowSums(across(all_of(preguntas), ~.x == 0)) == length(preguntas)
  ) %>%
  filter(!todo_cero) %>%
  select(-todo_cero)

#Utilizamos el comando skimr para darnos una idea general de los datos

skimr::skim(df)

# ── Data Summary ────────────────────────
# Values
# Name                       df    
# Number of rows             650   
# Number of columns          49    
# _______________________          
# Column type frequency:           
#   character                17    
# numeric                  32    
# ________________________         
# Group variables            None  
# 
# ── Variable type: character ────────────────────────────────────────────────────────────
# skim_variable                              n_missing complete_rate min max empty
# 1 institucion_e                                      0             1   2   3     0
# 2 sexo_e                                             0             1   1   1     0
# 3 grado_e                                            0             1   1   1     0
# 4 cod_estudiante                                     0             1   1   3     0
# 5 Llave_estudiantes                                  0             1   6   9     0
# 6 Llave_profes                                       0             1   4   5     0
# 7 genero_d_e                                         0             1   1   9     0
# 8 escolaridad_d_e                                    0             1   1  15     0
# 9 Titulo_profesional_d_e                             0             1   1  55     0
# 10 participación_cursos_pedagogía_d_e                 0             1   1   2     0
# 11 participación_cursos_pedagogía_detalle_d_e         0             1   1  23     0
# 12 genero_d_s                                         0             1   1   9     0
# 13 escolaridad_d_s                                    0             1   1  20     0
# 14 Titulo_profesional_d_s                             0             1   1  25     0
# 15 participación_cursos_pedagogía_d_s                 0             1   1   2     0
# 16 participación_cursos_pedagogía_detalle_d_s         0             1   1  83     0
# 17 escuela_normal                                     0             1   6   9     0
# n_unique whitespace
# 1        7          0
# 2        2          0
# 3        2          0
# 4      138          0
# 5      650          0
# 6       10          0
# 7        3          0
# 8        4          0
# 9        7          0
# 10        3          0
# 11        4          0
# 12        3          0
# 13        4          0
# 14        5          0
# 15        3          0
# 16        6          0
# 17        2          0
# 
# ── Variable type: numeric ──────────────────────────────────────────────────────────────
# skim_variable          n_missing complete_rate   mean     sd p0 p25 p50 p75 p100
# 1 18_criterio1                   0         1      1.28   0.772  0   1   1   2    3
# 2 18_criterio_2                  0         1      1.29   0.801  0   1   1   2    3
# 3 18_criterio3                   0         1      1.45   0.830  0   1   1   2    3
# 4 18_afirmacionA                 0         1      3.83   1.58   0   3   5   5    5
# 5 18_afirmacionB                 0         1      2.43   1.60   0   1   2   4    5
# 6 18_afirmacionC                 0         1      2.32   1.39   0   1   2   3    5
# 7 18_afirmacionD                 0         1      3.07   1.63   0   2   3   5    5
# 8 22_criterio1                   0         1      1.34   1.17   0   0   1   2    3
# 9 22_criterio2                   0         1      1.24   1.11   0   0   1   2    3
# 10 22_criterio3                   0         1      1.21   1.08   0   0   1   2    3
# 11 22_criterio4                   0         1      1.16   1.06   0   0   1   2    3
# 12 22_criterio5                   0         1      1.27   1.12   0   0   1   2    3
# 13 23_criterio1                   0         1      1.10   1.00   0   0   1   2    3
# 14 23_criterio2                   0         1      0.858  0.841  0   0   1   1    3
# 15 23_criterio3                   0         1      0.935  0.917  0   0   1   2    3
# 16 23_criterio4                   0         1      0.937  0.892  0   0   1   2    3
# 17 7_9_criterio1                  0         1      1.42   0.835  0   1   1   2    4
# 18 7_9_criterio2                  0         1      1.26   0.757  0   1   1   2    4
# 19 7_9_criterio3                  0         1      1.26   0.756  0   1   1   2    4
# 20 14_16_criterio1                0         1      1.39   0.942  0   1   1   2    4
# 21 14_16_criterio2                0         1      1.20   0.881  0   1   1   2    4
# 22 14_16_criterio3                0         1      1.16   0.841  0   1   1   2    4
# 23 G1_criterio1                   0         1      1.13   0.987  0   0   1   2    4
# 24 G1_criterio2                   0         1      1.13   0.989  0   0   1   2    4
# 25 G1_criterio3                   0         1      1.10   0.972  0   0   1   2    4
# 26 G1_criterio4                   0         1      1.06   0.962  0   0   1   1    4
# 27 edad_d_e                     156         0.76  55.2    6.13  37  50  60  61   61
# 28 experiencia_d_e              174         0.732 29.9    9.99  11  30  31  37   42
# 29 tiempo_institucion_d_e       174         0.732 17.3   10.8    1   7  25  27   31
# 30 edad_d_s                     276         0.575 44.5    6.25  35  35  45  50   51
# 31 experiencia_d_s              276         0.575 13.5    7.72   0  12  12  21   21
# 32 tiempo_institucion_d_s       276         0.575  3.46   5.43   0   1   1   2   16
# hist 
# 1 ▂▇▁▅▁
# 2 ▂▇▁▃▁
# 3 ▂▇▁▇▂
# 4 ▂▁▂▂▇
# 5 ▇▅▃▂▃
# 6 ▇▇▅▃▂
# 7 ▇▃▇▆▇
# 8 ▇▃▁▆▅
# 9 ▇▅▁▆▃
# 10 ▇▅▁▆▃
# 11 ▇▆▁▆▃
# 12 ▇▅▁▆▃
# 13 ▇▃▁▇▁
# 14 ▇▇▁▃▁
# 15 ▇▇▁▅▁
# 16 ▇▆▁▅▁
# 17 ▂▇▆▂▁
# 18 ▂▇▃▁▁
# 19 ▂▇▃▁▁
# 20 ▅▇▇▂▁
# 21 ▃▇▃▁▁
# 22 ▃▇▃▁▁
# 23 ▆▇▃▁▁
# 24 ▆▇▃▁▁
# 25 ▅▇▃▁▁
# 26 ▅▇▃▁▁
# 27 ▁▁▇▁▇
# 28 ▃▁▁▇▇
# 29 ▇▁▁▅▅
# 30 ▅▁▃▃▇
# 31 ▃▁▅▁▇
# 32 ▇▁▁▁▂


#Vemos bastantes 0's por pregunta. Esto será importante al momento de
#calcular los índices

# Podemos ver que, de las variables de los desempeños, la media de ninguna está 
# pegada al máximo (3 o 4) o al mínimo (0), y su desviación estándar es distinta de 0.




### 0. Estadísticas descriptivas

## Número y Sexo Estudiantes, y Edad y Experiencia docentes

tabla_institucion <- df %>%
  mutate(
    Institución = institucion_e
  ) %>%
  group_by(Institución) %>%
  summarise(
    `Número de Estudiantes` = n(),
    `Número de Estudiantes Octavo` = sum(grado_e == 8, na.rm = T),
    `Número de estudiantes Noveno` = sum(grado_e == 9, na.rm = T),
    `Clase de Español*` = n_distinct(Llave_profes[!is.na(edad_d_e)]),
    `Clase de Sociales*` = n_distinct(Llave_profes[!is.na(edad_d_s)]),
    `% Estudiantes Mujeres` = mean(sexo_e=="F", na.rm=T)*100,
    `Edad Promedio Docentes español` = mean(edad_d_e, na.rm=T),
    `Experiencia Promedio Docentes Español` = mean(experiencia_d_e, na.rm=T),
    `Edad Promedio Docentes Sociales` = round(mean(edad_d_s, na.rm=T),0),
    `Experiencia Promedio Docentes Sociales` = mean(experiencia_d_s, na.rm=T)
  ) %>%
  mutate(
    across(where(is.numeric), ~round(.x,2))
  )


# Crear tabla


#Hacemos una función para crear una tabla, con buen formato de
#presentación


formatear_tabla <- function(datos, anchos, tamaño) {
  
  # Definimos bordes
  borde <- fp_border(
    color = "#555555",
    width = 1.2
  )

  #Definimos otros aspectos  
  flextable(datos) |>
    
    #Fuente
    font(fontname = "Garamond", part = "all") |>
    fontsize(size = tamaño, part = "all") |>
    color(color = "#000000", part = "all") |>
    
    #Alineación
    align(align = "center", part = "all") |>
    valign(valign = "center", part = "all") |>
    
    #Ancho de columnas
    width(j = seq_along(anchos),width = anchos) |>
    
    #Padding de márgenes internos
    padding(
      padding.top = 4,
      padding.bottom = 4,
      padding.left = 4,
      padding.right = 4,
      part = "all"
    ) |>
    
    #Eliminamos todos los bordes
    border_remove() |>
    
    #Aplicamos solamente los tres bordes horizontales
    hline_top(border = borde, part = "header") |>
    hline_bottom(border = borde, part = "header") |>
    hline(i = nrow(datos),border = borde, part = "body") |>
    
    #Propiedades generales
    set_table_properties(layout = "fixed",align = "center")
}


#Ahora una para exportarla a Word con su respectiva nota.

exportar_tabla_word <- function(tabla, nota, tamaño, archivo) {

  #Fuente y tamaño  
  parrafo_nota <- fpar(ftext(nota,
      prop = fp_text(font.family = "Garamond", font.size = tamaño,
        color = "#000000")),
    fp_p = fp_par(text.align = "justify")
  )

  #Lectura del archivo  
  read_docx() |>
    body_add_flextable(value = tabla) |>
    body_add_fpar(value = parrafo_nota) |>
    print(target = archivo)
}


#Creamos la tabla

#Anchos en pulgadas
anchos_1 <- c(
  0.72, 0.80, 0.79, 0.74, 0.67, 0.64,
  0.76, 0.69, 0.79, 0.69, 0.79
)

tabla_1 <- formatear_tabla(datos = tabla_institucion,
                           anchos = anchos_1,
                           tamaño = 10)

# Nota
nota_1 <- paste(
  "*Algunos docentes dictan la asignatura en varios grupos,",
  "Por esta razón, utilizamos el aula (la combinación",
  "Institución-grado) como unidad de medida y no al docente."
)


exportar_tabla_word(
  tabla = tabla_1,
  nota = nota_1,
  tamaño = 10,
  archivo = "../Figures/Tabla_1.docx"
)


#Queremos hacer regresiones, pero hacer muchas regresiones puede ser poco útil
#y muy exigente con los datos. Por ello, trataremos de agrupar los desempeños.




### 1. Análisis de correlación entre grupos de desempeños (entre preguntas).
#Se realiza correlación de Spearman al tratarse de puntajes ordinales.

# Pensamiento Crítico (Pregunta 18)

pc_vars <- c(
  "18_criterio1",
  "18_criterio_2",
  "18_criterio3"
)

cor(
  df[, pc_vars],
  use="pairwise.complete.obs",
  method = "spearman"
)

# 18_criterio1 18_criterio_2 18_criterio3
# 18_criterio1     1.0000000     0.8207106    0.7727680
# 18_criterio_2    0.8207106     1.0000000    0.7899124
# 18_criterio3     0.7727680     0.7899124    1.0000000

#Correlación existente y, al parecer, no reduntante.


# Construcción de una Narrativa (Pregunta 22)

cn_vars <- c(
  "22_criterio1",
  "22_criterio2",
  "22_criterio3",
  "22_criterio4",
  "22_criterio5"
)

cor(
  df[, cn_vars],
  use="pairwise.complete.obs",
  method = "spearman"
)

# 22_criterio1 22_criterio2 22_criterio3 22_criterio4
# 22_criterio1    1.0000000    0.9516379    0.9547552    0.9388536
# 22_criterio2    0.9516379    1.0000000    0.9610144    0.9572584
# 22_criterio3    0.9547552    0.9610144    1.0000000    0.9547616
# 22_criterio4    0.9388536    0.9572584    0.9547616    1.0000000
# 22_criterio5    0.9450475    0.9598740    0.9561252    0.9515989
# 22_criterio5
# 22_criterio1    0.9450475
# 22_criterio2    0.9598740
# 22_criterio3    0.9561252
# 22_criterio4    0.9515989
# 22_criterio5    1.0000000

#Correlación existente y algo alta.


# Elaboración de propuestas (Pregunta 23)

ep_vars <- c(
  "23_criterio1",
  "23_criterio2",
  "23_criterio3",
  "23_criterio4"
  )

cor(
  df[, ep_vars],
  use="pairwise.complete.obs",
  method = "spearman"
)

# 23_criterio1 23_criterio2 23_criterio3 23_criterio4
# 23_criterio1    1.0000000    0.9241935    0.9339202    0.9399308
# 23_criterio2    0.9241935    1.0000000    0.9574992    0.9532167
# 23_criterio3    0.9339202    0.9574992    1.0000000    0.9514206
# 23_criterio4    0.9399308    0.9532167    0.9514206    1.0000000

#Correlación existente y un poco alta.


# Argumentación (Preguntas 7 y 9, 14 y 16)

arg_vars <- c(
  "7_9_criterio1",
  "7_9_criterio2",
  "7_9_criterio3",
  "14_16_criterio1",
  "14_16_criterio2",
  "14_16_criterio3"
)

cor(
  df[, arg_vars],
  use="pairwise.complete.obs",
  method = "spearman"
)

# 7_9_criterio1 7_9_criterio2 7_9_criterio3 14_16_criterio1
# 7_9_criterio1       1.0000000     0.7890987     0.7453870       0.2252169
# 7_9_criterio2       0.7890987     1.0000000     0.8197833       0.1787008
# 7_9_criterio3       0.7453870     0.8197833     1.0000000       0.1184136
# 14_16_criterio1     0.2252169     0.1787008     0.1184136       1.0000000
# 14_16_criterio2     0.2030441     0.2050043     0.1316711       0.8643871
# 14_16_criterio3     0.1904750     0.1957941     0.1445410       0.8548938
# 14_16_criterio2 14_16_criterio3
# 7_9_criterio1         0.2030441       0.1904750
# 7_9_criterio2         0.2050043       0.1957941
# 7_9_criterio3         0.1316711       0.1445410
# 14_16_criterio1       0.8643871       0.8548938
# 14_16_criterio2       1.0000000       0.9187868
# 14_16_criterio3       0.9187868       1.0000000

#Acá vemos algo interesante y es que parece haber una correlación entre preguntas,
#y no entre desempeños evaluados. Las preguntas 14 - 16 no parecen tener mucho
#que ver con las preguntas 7 - 9.

#Agrupamos entonces acorde, y recalculamos matriz de correlaciones:

#7 - 9

arg_vars_1 <- c(
  "7_9_criterio1",
  "7_9_criterio2",
  "7_9_criterio3"
)

cor(
  df[, arg_vars_1],
  use="pairwise.complete.obs",
  method = "spearman"
)

# 7_9_criterio1 7_9_criterio2 7_9_criterio3
# 7_9_criterio1     1.0000000     0.7890987     0.7453870
# 7_9_criterio2     0.7890987     1.0000000     0.8197833
# 7_9_criterio3     0.7453870     0.8197833     1.0000000

#Correlación existente y, al parecer, no redundante,


#14 - 16

arg_vars_2 <- c(
  "14_16_criterio1",
  "14_16_criterio2",
  "14_16_criterio3"
)

cor(
  df[, arg_vars_2],
  use="pairwise.complete.obs",
  method = "spearman"
)

# 14_16_criterio1 14_16_criterio2 14_16_criterio3
# 14_16_criterio1       1.0000000       0.8643871       0.8548938
# 14_16_criterio2       0.8643871       1.0000000       0.9187868
# 14_16_criterio3       0.8548938       0.9187868       1.0000000

#Correlación existente y, al parecer, no redundante,


# Lectura de datos (Pregunta Gráfica 1)

ld_vars <- c(
  "G1_criterio1",
  "G1_criterio2",
  "G1_criterio3",
  "G1_criterio4"
)

cor(
  df[, ld_vars],
  use="pairwise.complete.obs",
  method = "spearman"
)

# G1_criterio1 G1_criterio2 G1_criterio3 G1_criterio4
# G1_criterio1    1.0000000    0.9085370    0.9110794    0.8478622
# G1_criterio2    0.9085370    1.0000000    0.9170953    0.8457653
# G1_criterio3    0.9110794    0.9170953    1.0000000    0.8459619
# G1_criterio4    0.8478622    0.8457653    0.8459619    1.0000000

#Correlación existente y, al parecer, no redundante.



##Hacemos un cuadro de correlaciones de todos los desempeños

vars <- c(
  "18_criterio1",
  "18_criterio_2",
  "18_criterio3",
  "22_criterio1",
  "22_criterio2",
  "22_criterio3",
  "22_criterio4",
  "22_criterio5",
  "23_criterio1",
  "23_criterio2",
  "23_criterio3",
  "23_criterio4",
  "7_9_criterio1",
  "7_9_criterio2",
  "7_9_criterio3",
  "14_16_criterio1",
  "14_16_criterio2",
  "14_16_criterio3",
  "G1_criterio1",
  "G1_criterio2",
  "G1_criterio3",
  "G1_criterio4"
)

#Matriz base de correlaciones de Spearman

df_cor <- df[, vars, drop = FALSE]

cor_test <- psych::corr.test(
  df_cor,
  use = "pairwise",
  method = "spearman",
  adjust = "none"
)

R <- cor_test$r
P <- cor_test$p


#Ajuste por Comparaciones Múltiples (Benjamini-Hochberg)

P_adj <- matrix(
  NA_real_,
  nrow = nrow(P),
  ncol = ncol(P),
  dimnames = dimnames(P)
)

P_adj[upper.tri(P_adj)] <- p.adjust(
  P[upper.tri(P)],
  method = "BH"
)

P_adj[lower.tri(P_adj)] <- t(P_adj)[lower.tri(P_adj)]

diag(P_adj) <- 0

#Estrellas de significancia
stars <- matrix(
  "",
  nrow = nrow(P_adj),
  ncol = ncol(P_adj),
  dimnames = dimnames(P_adj)
)

stars[P_adj < .05] <- "*"
stars[P_adj < .01] <- "**"
stars[P_adj < .001] <- "***"

#Matriz de correlación
cor_format <- matrix(
  paste0(
    sprintf("%.2f", R),
    stars
  ),
  nrow = nrow(R),
  ncol = ncol(R),
  dimnames = dimnames(R)
)

#Dejar solo matriz triangular inferior
cor_format[upper.tri(cor_format)] <- ""
diag(cor_format) <- "1"

matriz_cor <- as.data.frame(
  cor_format,
  check.names = FALSE
)

matriz_cor <- tibble::rownames_to_column(
  matriz_cor,
  "Criterio"
)


#Creamos la tabla de matriz general de correlaciones:

anchos_12 = c(0.3, 0.3, 0.3,
              0.3, 0.3, 0.3,
              0.3, 0.3, 0.3,
              0.3, 0.3, 0.3,
              0.3, 0.3, 0.3,
              0.3, 0.3, 0.3,
              0.3, 0.3, 0.3,
              0.3)

tabla_12 <- formatear_tabla(datos = matriz_cor,
                           anchos = anchos_12,
                           tamaño = 4)

# Nota
nota_12 <- paste(
  "Nota: * p < 0.05; ** p < 0.01; *** p < 0.001. Los valores p fueron ajustados mediante el procedimiento de Benjamini-Hochberg. Se presenta la matriz triangular inferior."
)


exportar_tabla_word(
  tabla = tabla_12,
  nota = nota_12,
  tamaño = 10,
  archivo = "../Figures/Tabla_12.docx"
)

#Con esto confirmamos que entre preguntas hay correlación, pero no tan alta como
#entre desempeños, salvo para los dos grupos de preguntas de Argumentación.



##Es importante reportar las correlaciones de la habilidad de Argumentación,
#tanto entre ellas, como por fuera de ellas.


#Reportamos en una tabla.

#Matriz de tamaños muestrales por par.

N <- matrix(
  NA_integer_,
  nrow = length(vars),
  ncol = length(vars),
  dimnames = list(vars, vars)
)

for (i in seq_along(vars)) {
  for (j in seq_along(vars)) {
    
    N[i, j] <- sum(
      complete.cases(
        df_cor[, c(vars[i], vars[j]), drop = FALSE]
      )
    )
    
  }
}

#Función para resumir grupos de correlaciones.

resumir_correlaciones <- function(grupo_1, grupo_2, nombre,
                                  mismo_grupo = FALSE) {
  
  if (mismo_grupo) {
    
    pares <- t(combn(grupo_1, 2))
    
    variable_1 <- pares[, 1]
    variable_2 <- pares[, 2]
    
  } else {
    
    pares <- expand.grid(
      variable_1 = grupo_1,
      variable_2 = grupo_2,
      stringsAsFactors = FALSE
    )
    
    variable_1 <- pares$variable_1
    variable_2 <- pares$variable_2
    
  }
  
  rho <- mapply(
    function(x, y) R[x, y],
    variable_1,
    variable_2
  )
  
  n_par <- mapply(
    function(x, y) N[x, y],
    variable_1,
    variable_2
  )
  
  # Transformación z de Fisher para el promedio
  rho_lim <- pmax(
    pmin(rho, 0.999999),
    -0.999999
  )
  
  rho_media <- tanh(
    mean(atanh(rho_lim), na.rm = TRUE)
  )
  
  data.frame(
    Asociacion = nombre,
    Pares = length(rho),
    Rho_media = round(rho_media, 3),
    Mediana = round(median(rho, na.rm = TRUE), 3),
    Minimo = round(min(rho, na.rm = TRUE), 3),
    Maximo = round(max(rho, na.rm = TRUE), 3),
    N_minimo = min(n_par, na.rm = TRUE),
    N_maximo = max(n_par, na.rm = TRUE)
  )
}

#Creamos la tabla

resumen_A <- resumir_correlaciones(
  arg_vars_1,
  arg_vars_1,
  "Dentro de Argumentación A",
  mismo_grupo = TRUE
)

resumen_B <- resumir_correlaciones(
  arg_vars_2,
  arg_vars_2,
  "Dentro de Argumentación B",
  mismo_grupo = TRUE
)

resumen_AB <- resumir_correlaciones(
  arg_vars_1,
  arg_vars_2,
  "Entre Argumentación A y B",
  mismo_grupo = FALSE
)

tabla_resumen <- rbind(
  resumen_A,
  resumen_B,
  resumen_AB
)

names(tabla_resumen) <- c(
  "Tipo de Asociación",
  "Pares",
  "Rho media",
  "Mediana",
  "Mínimo",
  "Máximo",
  "N"
)

tabla_resumen <- tabla_resumen[,-8]

#Creamos y exportamos
anchos_3 = c(1.6, 0.5, 0.7, 0.65, 0.6,
              0.65, 0.6)

tabla_3 <- formatear_tabla(datos = tabla_resumen,
                            anchos = anchos_3,
                            tamaño = 9)

nota_3 <- paste(
  "Nota: la correlación media se calculó mediante la transformación z de Fisher. Los valores mínimo y máximo corresponden a los coeficientes individuales."
)


exportar_tabla_word(
  tabla = tabla_3,
  nota = nota_3,
  tamaño = 9,
  archivo = "../Figures/Tabla_3.docx"
)




### 2. Cálculo del Alfa de Cronbach para ver si cada criterio funciona como escala


calcular_alpha <- function(data, variables) {
  
  datos <- data[, variables]
  
  matriz_spearman <- cor(
    datos,
    method = "spearman",
    use = "pairwise.complete.obs"
  )
  
  resultado <- psych::alpha(
    matriz_spearman,
    n.obs = nrow(datos),
    check.keys = FALSE
  )
  
  resultado$total$raw_alpha
}

alpha_pc <- calcular_alpha(df, pc_vars) #[1] 0.9206095
alpha_cn <- calcular_alpha(df, cn_vars) #[1] 0.9902528
alpha_ep <- calcular_alpha(df, ep_vars) #[1] 0.9852128
alpha_arg_a <- calcular_alpha(df, arg_vars_1) #[1] 0.9162317
alpha_arg_b <- calcular_alpha(df, arg_vars_2) #[1] 0.956268
alpha_ld <- calcular_alpha(df, ld_vars) #[1] 0.9668468

#Test de drop

#Pensamiento Crítico

psych::alpha(df[, pc_vars])$alpha.drop

# raw_alpha std.alpha   G6(smc) average_r       S/N    alpha se var.r
# 18_criterio1  0.9038727 0.9041901 0.8251340 0.8251340  9.437330 0.007525746    NA
# 18_criterio_2 0.8967880 0.8980668 0.8149921 0.8149921  8.810348 0.008034842    NA
# 18_criterio3  0.9171245 0.9174486 0.8474873 0.8474873 11.113665 0.006486272    NA
# med.r
# 18_criterio1  0.8251340
# 18_criterio_2 0.8149921
# 18_criterio3  0.8474873


#Construcción de una Narrativa

psych::alpha(
  df[, cn_vars]
)

#0.99

psych::alpha(df[, cn_vars])$alpha.drop

# raw_alpha std.alpha   G6(smc) average_r      S/N     alpha se        var.r
# 22_criterio1 0.9860961 0.9862618 0.9818868 0.9472223 71.78959 0.0008823964 2.744819e-05
# 22_criterio2 0.9838070 0.9843482 0.9797431 0.9402009 62.89061 0.0010203846 8.164019e-05
# 22_criterio3 0.9840556 0.9845236 0.9799160 0.9408412 63.61460 0.0010075332 9.740486e-05
# 22_criterio4 0.9859775 0.9863025 0.9819740 0.9473727 72.00615 0.0008896761 2.633930e-05
# 22_criterio5 0.9845843 0.9851152 0.9808728 0.9430058 66.18259 0.0009745134 1.035990e-04
# med.r
# 22_criterio1 0.9472092
# 22_criterio2 0.9418177
# 22_criterio3 0.9418278
# 22_criterio4 0.9475033
# 22_criterio5 0.9452532


#Elaboración de Propuestas

psych::alpha(
  df[, ep_vars]
)

#0.98

psych::alpha(df[, ep_vars])$alpha.drop

# raw_alpha std.alpha   G6(smc) average_r      S/N    alpha se        var.r
# 23_criterio1 0.9756142 0.9762853 0.9648684 0.9320774 41.16790 0.001628328 4.336752e-06
# 23_criterio2 0.9711727 0.9726190 0.9600418 0.9221217 35.52164 0.001918629 1.096993e-04
# 23_criterio3 0.9681656 0.9711337 0.9594605 0.9181278 33.64247 0.002089027 4.128283e-04
# 23_criterio4 0.9662643 0.9691809 0.9560556 0.9129106 31.44736 0.002223001 3.788023e-04
# med.r
# 23_criterio1 0.9329301
# 23_criterio2 0.9264904
# 23_criterio3 0.9264904
# 23_criterio4 0.9101708


#Argumentación

#arg_vars_1

psych::alpha(
  df[, arg_vars_1]
)

#0.93

psych::alpha(df[, arg_vars_1])$alpha.drop

# raw_alpha std.alpha   G6(smc) average_r       S/N    alpha se var.r
# 7_9_criterio1 0.9223725 0.9223734 0.8559304 0.8559304 11.882181 0.006089563    NA
# 7_9_criterio2 0.8776663 0.8801013 0.7858759 0.7858759  7.340377 0.009474368    NA
# 7_9_criterio3 0.8974595 0.8998114 0.8178701 0.8178701  8.981175 0.007930373    NA
# med.r
# 7_9_criterio1 0.8559304
# 7_9_criterio2 0.7858759
# 7_9_criterio3 0.8178701


#arg_vars_2

psych::alpha(
  df[, arg_vars_2]
)

#0.96

psych::alpha(df[, arg_vars_2])$alpha.drop

# raw_alpha std.alpha   G6(smc) average_r      S/N    alpha se var.r
# 14_16_criterio1 0.9590343 0.9595695 0.9222811 0.9222811 23.73378 0.003190773    NA
# 14_16_criterio2 0.9292103 0.9324448 0.8734393 0.8734393 13.80270 0.005406034    NA
# 14_16_criterio3 0.9412272 0.9423726 0.8910252 0.8910252 16.35286 0.004559819    NA
# med.r
# 14_16_criterio1 0.9222811
# 14_16_criterio2 0.8734393
# 14_16_criterio3 0.8910252

#arg_vars

psych::alpha(
  df[, arg_vars]
)

#0.84

psych::alpha(df[, arg_vars])$alpha.drop

# raw_alpha std.alpha   G6(smc) average_r      S/N   alpha se     var.r
# 7_9_criterio1   0.8211778 0.8148507 0.9330418 0.4681443 4.401046 0.01228550 0.1301881
# 7_9_criterio2   0.8177189 0.8124485 0.9187179 0.4642017 4.331869 0.01245601 0.1228694
# 7_9_criterio3   0.8281118 0.8240867 0.9271393 0.4837174 4.684618 0.01183452 0.1149042
# 14_16_criterio1 0.8082748 0.8128734 0.9269487 0.4648959 4.343976 0.01368265 0.1088648
# 14_16_criterio2 0.7966789 0.8044493 0.9150845 0.4513792 4.113763 0.01439943 0.1093082
# 14_16_criterio3 0.7981747 0.8063439 0.9191706 0.4543745 4.163794 0.01435723 0.1104979
# med.r
# 7_9_criterio1   0.2318540
# 7_9_criterio2   0.2322164
# 7_9_criterio3   0.2343055
# 14_16_criterio1 0.2342945
# 14_16_criterio2 0.2297759
# 14_16_criterio3 0.2343055


#Lectura de Datos

psych::alpha(
  df[, ld_vars]
)

#0.97

psych::alpha(df[, ld_vars])$alpha.drop


# raw_alpha std.alpha   G6(smc) average_r      S/N    alpha se        var.r
# G1_criterio1 0.9558979 0.9558699 0.9380599 0.8783468 21.66026 0.003028388 9.956401e-04
# G1_criterio2 0.9553785 0.9553498 0.9370909 0.8770306 21.39631 0.003061387 9.213466e-04
# G1_criterio3 0.9550236 0.9549989 0.9358972 0.8761439 21.22167 0.003072244 6.694270e-04
# G1_criterio4 0.9683985 0.9684368 0.9534764 0.9109330 30.68250 0.002147533 1.995442e-05
# med.r
# G1_criterio1 0.8618496
# G1_criterio2 0.8605715
# G1_criterio3 0.8618496
# G1_criterio4 0.9120588


##Todas poseen un Alpha de Cronbach muy alto. Es decir que poseen consistencia
#interna. Por esto, y por su correlación, elaboraremos índices por desempeño.


##Antes de reportar los resultados de consistencia, debemos reportar
#qué criterios corresponden a qué habilidad, cuántas preguntas se
#evalúa en cada habilidad, y qué escala maneja.

#Lo hacemos mediante una tabla.

#Creamos tibble
tabla_criterios_habilidades <- tibble(
  Habilidad = c(
    "Pensamiento Crítico",
    "Construcción de una Narrativa",
    "Elaboración de Propuestas",
    "Argumentación",
    "Lectura de Datos"
  ),
  `Número de las Preguntas Correspondientes del Instrumento` = 
    c(18, 22, 23, "7 - 9, 14 - 16", 19),
  `Número de Criterios Evaluados` = c(3, 5, 4, 3, 4),
  `Escala de Niveles de Desempeño` = c(
    "0 – 3", "0 – 3", "0 – 3", "0 – 4", "0 – 4")
)

#Creamos y exportamos tabla.

anchos_2 = c(2, 1.2, 0.8, 0.8)

tabla_2 <- formatear_tabla(datos = tabla_criterios_habilidades,
                           anchos = anchos_2,
                           tamaño = 10)

nota_2 <- paste("")

exportar_tabla_word(
  tabla = tabla_2,
  nota = nota_2,
  tamaño = 9,
  archivo = "../Figures/Tabla_2.docx"
)



##Elaboramos una tabla con las correlaciones de Spearman y alphas

#Calculamos las correlaciones medias entre variables por habilidad

correlacion_media_spearman <- function(datos, variables) {
  
  R <- cor(
    datos[, variables, drop = FALSE],
    method = "spearman",
    use = "pairwise.complete.obs"
  )
  
  rho <- R[upper.tri(R)]
  rho <- rho[!is.na(rho)]
  
  tanh(mean(atanh(pmax(pmin(rho, 0.999999), -0.999999))))
  
}

cor_m_pc <- correlacion_media_spearman(df, pc_vars)
cor_m_cn <- correlacion_media_spearman(df, cn_vars)
cor_m_ep <- correlacion_media_spearman(df, ep_vars)
cor_m_arg_a <- correlacion_media_spearman(df, arg_vars_1)
cor_m_arg_b <- correlacion_media_spearman(df, arg_vars_2)
cor_m_ld <- correlacion_media_spearman(df, ld_vars)

# Datos de la tabla
tabla_consistencia <- tibble(
  Dimensión = c(
    "Pensamiento Crítico",
    "Construcción de una Narrativa",
    "Elaboración de Propuestas",
    "Argumentación A",
    "Argumentación B",
    "Lectura de Datos"
  ),
  `N.° de criterios` = c(3, 5, 4, 3, 3, 4),
  `Alfa de Cronbach (Spearman)` = c(alpha_pc, alpha_cn, alpha_ep, alpha_arg_a,
                         alpha_arg_b, alpha_ld),
  `Correlación media (Spearman)` = c(cor_m_pc, cor_m_cn, cor_m_ep,
                                      cor_m_arg_a, cor_m_arg_b, 
                                      cor_m_ld)
)

# Crear tabla

anchos_4 = c(1.96, 1.18, 1.37, 1.57)

tabla_4 <- formatear_tabla(datos = tabla_consistencia,
                           anchos = anchos_4,
                           tamaño = 10)

nota_4 = paste("Nota: El alfa de Cronbach se calculó a partir de matrices de correlaciones de Spearman.",
               "La correlación media corresponde al promedio de las correlaciones",
               "bivariadas entre los criterios de cada dimensión.")

exportar_tabla_word(
  tabla = tabla_4,
  nota = nota_4,
  tamaño = 8,
  archivo = "../Figures/Tabla_4.docx"
)




### 3. Construcción de índices por desempeño

#Realizamos un promedio entre los puntajes alcanzados en cada
#criterio de cada desempeño.

#Pensamiento Crítico

df$indice_pc <-
  rowMeans(
    df[, pc_vars]
  )

sum(is.na(df$indice_pc))
#[1] 0


#Construcción de una Narrativa

df$indice_cn <-
  rowMeans(
    df[, cn_vars]
  )

sum(is.na(df$indice_cn))
#[1] 0

#Elaboración de Propuestas

df$indice_ep <-
  rowMeans(
    df[, ep_vars]
  )

sum(is.na(df$indice_ep))
#[1] 0

#Argumentación A

df$indice_arg_a <-
  rowMeans(
    df[, arg_vars_1]
  )

sum(is.na(df$indice_arg_a))
# [1] 0


#Convertimos el índice para que quede en escala 0-3
df$indice_arg_a_escala <- df$indice_arg_a*2/3
sum(is.na(df$indice_arg_a_escala))
# [1] 0

#Argumentación B

df$indice_arg_b <-
  rowMeans(
    df[, arg_vars_2]
  )

sum(is.na(df$indice_arg_b))
# [1] 0


#Convertimos el índice para que quede en escala 0-3
df$indice_arg_b_escala <- df$indice_arg_b*2/3
sum(is.na(df$indice_arg_b_escala))
# [1] 0

#Argumentación Combinada

df$indice_arg <- rowMeans(
  df[, c("indice_arg_a", "indice_arg_b")],
  na.rm = TRUE
)

sum(is.na(df$indice_arg))
# [1] 0


#Convertimos el índice para que quede en escala 0-3
df$indice_arg_escala <- df$indice_arg*2/3
sum(is.na(df$indice_arg_escala))
# [1] 0

#Lectura de Datos

df$indice_ld <-
  rowMeans(
    df[, ld_vars]
  )

sum(is.na(df$indice_ld))
# [1] 0

#Convertimos el índice para que quede en escala 0-3
df$indice_ld_escala <- df$indice_ld*2/3
sum(is.na(df$indice_ld_escala))
#[1] 0

#Revisamos valores de índices

indices <- c(
  "indice_pc",
  "indice_cn",
  "indice_ep",
  "indice_arg_a",
  "indice_arg_b",
  "indice_arg",
  "indice_ld"
)

variables <- df %>%
  select(indices)

psych::describe(variables)

# vars   n mean   sd median trimmed  mad min max range skew kurtosis   se
# indice_pc      1 650 1.34 0.75   1.33    1.33 0.49   0 3.0   3.0 0.09    -0.05 0.03
# indice_cn      2 650 1.24 1.08   1.20    1.18 1.78   0 3.0   3.0 0.15    -1.39 0.04
# indice_ep      3 650 0.96 0.89   1.00    0.89 1.48   0 3.0   3.0 0.33    -0.99 0.03
# indice_arg_a    4 650 1.31 0.73   1.00    1.30 0.49   0 4.0   4.0 0.43     0.70 0.03
# indice_arg_b    5 650 1.25 0.86   1.00    1.20 0.99   0 4.0   4.0 0.39     0.19 0.03
# indice_arg      6 650 1.28 0.62   1.17    1.23 0.49   0 3.5   3.5 0.79     0.75 0.02
# indice_ld      7 650 1.10 0.93   1.00    0.99 0.74   0 4.0   4.0 0.85     0.81 0.04




###4. Análisis Factorial Exploratorio Criterios-Habilidades.

#Es importante verificar qué estructura explica mejor los datos, si una
#con 5 o con 6 factores (ya que argumentación se divide en dos).

#Primero probamos con correlaciones de Pearson


#Función para realizar el análisis exploratorio

analisis_exploratorio <- function(datos, nombre) {
  
  # Trabajar con casos completos para mantener
  # una misma muestra en todos los cálculos
  datos <- na.omit(datos)
  
  cat("\n====================================\n")
  cat("ANÁLISIS:", nombre, "\n")
  cat("Observaciones:", nrow(datos), "\n")
  cat("Variables:", ncol(datos), "\n")
  cat("====================================\n")
  
  # Matriz de correlaciones de Pearson
  R <- cor(datos, method = "pearson")
  
  # KMO
  cat("\n--- KMO ---\n")
  print(KMO(R))
  
  # Prueba de esfericidad de Bartlett
  cat("\n--- Bartlett ---\n")
  print(cortest.bartlett(R, n = nrow(datos)))
  
  # Análisis paralelo: recomendación del número de factores
  cat("\n--- Análisis paralelo ---\n")
  
  paralelo <- fa.parallel(
    datos,
    fa = "fa",
    fm = "minres",
    cor = "cor",
    n.iter = 500,
    main = paste("Análisis paralelo:", nombre)
  )
  
  numero_factores <- paralelo$nfact
  
  cat("\nNúmero de factores recomendado:", numero_factores, "\n")
  
  # Si el análisis paralelo recomienda al menos un factor,
  # estimar la solución factorial correspondiente
  if (numero_factores >= 1) {
    
    rotacion <- if (numero_factores == 1) "none" else "oblimin"
    
    modelo <- fa(
      R,
      nfactors = numero_factores,
      n.obs = nrow(datos),
      rotate = rotacion,
      fm = "minres"
    )
    
    cat("\n--- Solución factorial ---\n")
    print(modelo)
    
    return(list(
      matriz_correlaciones = R,
      analisis_paralelo = paralelo,
      numero_factores = numero_factores,
      modelo = modelo
    ))
    
  } else {
    cat("\nEl análisis paralelo no recomienda retener factores.\n")
    
    return(list(
      matriz_correlaciones = R,
      analisis_paralelo = paralelo,
      numero_factores = numero_factores,
      modelo = NULL
    ))
  }
}


#Análisis de los 22 criterios

criterios <- c(
  "18_criterio1", "18_criterio_2", "18_criterio3",
  paste0("22_criterio", 1:5),
  paste0("23_criterio", 1:4),
  paste0("7_9_criterio", 1:3),
  paste0("14_16_criterio", 1:3),
  paste0("G1_criterio", 1:4)
)

datos_criterios <- df[, criterios]

resultado_criterios <- analisis_exploratorio(
  datos_criterios,
  "22 criterios de las rúbricas"
)

# ====================================
#   ANÁLISIS: 22 criterios de las rúbricas 
# Observaciones: 650 
# Variables: 22 
# ====================================
#   
#   --- KMO ---
#   Kaiser-Meyer-Olkin factor adequacy
# Call: KMO(r = R)
# Overall MSA =  0.91
# MSA for each item = 
#   18_criterio1   18_criterio_2    18_criterio3    22_criterio1 
# 0.85            0.85            0.85            0.94 
# 22_criterio2    22_criterio3    22_criterio4    22_criterio5 
# 0.95            0.95            0.96            0.96 
# 23_criterio1    23_criterio2    23_criterio3    23_criterio4 
# 0.94            0.93            0.93            0.92 
# 7_9_criterio1   7_9_criterio2   7_9_criterio3 14_16_criterio1 
# 0.88            0.80            0.82            0.89 
# 14_16_criterio2 14_16_criterio3    G1_criterio1    G1_criterio2 
# 0.82            0.86            0.92            0.92 
# G1_criterio3    G1_criterio4 
# 0.92            0.95 
# 
# --- Bartlett ---
#   $chisq
# [1] 20887.59
# 
# $p.value
# [1] 0
# 
# $df
# [1] 231
# 
# 
# --- Análisis paralelo ---
#   Parallel analysis suggests that the number of factors =  6  and the number of components =  NA 
# 
# Número de factores recomendado: 6 
# 
# --- Solución factorial ---
#   Factor Analysis using method =  minres
# Call: fa(r = R, nfactors = numero_factores, n.obs = nrow(datos), rotate = rotacion, 
#          fm = "minres")
# Standardized loadings (pattern matrix) based upon correlation matrix
# MR5   MR2   MR1   MR4   MR3   MR6   h2    u2 com
# 18_criterio1     0.00  0.01 -0.02 -0.01  0.93 -0.03 0.84 0.159   1
# 18_criterio_2    0.01  0.01  0.01  0.02  0.91  0.01 0.86 0.142   1
# 18_criterio3    -0.01 -0.02  0.02  0.00  0.89  0.03 0.80 0.204   1
# 22_criterio1     0.95 -0.01  0.03  0.00  0.00  0.00 0.93 0.070   1
# 22_criterio2     0.98  0.00 -0.01  0.01  0.00  0.00 0.96 0.042   1
# 22_criterio3     0.98 -0.01  0.01  0.00  0.00  0.01 0.96 0.044   1
# 22_criterio4     0.96  0.03 -0.03  0.01  0.00  0.00 0.93 0.069   1
# 22_criterio5     0.98 -0.01  0.01 -0.01  0.00 -0.01 0.95 0.053   1
# 23_criterio1    -0.03  0.94  0.05 -0.02  0.00  0.01 0.89 0.108   1
# 23_criterio2     0.04  0.94 -0.02  0.02  0.01 -0.02 0.92 0.078   1
# 23_criterio3     0.00  0.96  0.00  0.01 -0.01  0.01 0.93 0.069   1
# 23_criterio4     0.00  0.98 -0.01  0.00  0.01  0.01 0.95 0.053   1
# 7_9_criterio1    0.03 -0.03 -0.02  0.05  0.00  0.86 0.75 0.248   1
# 7_9_criterio2    0.00 -0.01  0.01  0.01 -0.01  0.94 0.89 0.111   1
# 7_9_criterio3   -0.02  0.03  0.01 -0.05  0.01  0.91 0.83 0.169   1
# 14_16_criterio1  0.02  0.00  0.03  0.91  0.00 -0.03 0.85 0.152   1
# 14_16_criterio2 -0.01 -0.01 -0.03  0.98  0.01  0.02 0.94 0.055   1
# 14_16_criterio3  0.00  0.01  0.01  0.94  0.00  0.01 0.90 0.100   1
# G1_criterio1     0.01 -0.02  0.96 -0.03  0.03 -0.02 0.91 0.089   1
# G1_criterio2    -0.01  0.03  0.93  0.03  0.02  0.02 0.91 0.087   1
# G1_criterio3     0.01  0.00  0.94  0.00  0.01  0.02 0.91 0.085   1
# G1_criterio4    -0.01  0.01  0.92  0.01 -0.05 -0.01 0.82 0.184   1
# 
# MR5  MR2  MR1  MR4  MR3  MR6
# SS loadings           4.73 3.69 3.55 2.70 2.49 2.47
# Proportion Var        0.21 0.17 0.16 0.12 0.11 0.11
# Cumulative Var        0.21 0.38 0.54 0.67 0.78 0.89
# Proportion Explained  0.24 0.19 0.18 0.14 0.13 0.13
# Cumulative Proportion 0.24 0.43 0.61 0.75 0.87 1.00
# 
# With factor correlations of 
# MR5  MR2  MR1  MR4  MR3  MR6
# MR5 1.00 0.55 0.52 0.35 0.37 0.37
# MR2 0.55 1.00 0.46 0.32 0.35 0.32
# MR1 0.52 0.46 1.00 0.34 0.34 0.27
# MR4 0.35 0.32 0.34 1.00 0.28 0.23
# MR3 0.37 0.35 0.34 0.28 1.00 0.28
# MR6 0.37 0.32 0.27 0.23 0.28 1.00
# 
# Mean item complexity =  1
# Test of the hypothesis that 6 factors are sufficient.
# 
# df null model =  231  with the objective function =  32.59 with Chi Square =  20887.59
# df of  the model are 114  and the objective function was  0.7 
# 
# The root mean square of the residuals (RMSR) is  0 
# The df corrected root mean square of the residuals is  0.01 
# 
# The harmonic n.obs is  650 with the empirical chi square  6.24  with prob <  1 
# The total n.obs was  650  with Likelihood Chi Square =  448.13  with prob <  3.8e-41 
# 
# Tucker Lewis Index of factoring reliability =  0.967
# RMSEA index =  0.067  and the 90 % confidence intervals are  0.061 0.074
# BIC =  -290.24
# Fit based upon off diagonal values = 1
# Measures of factor score adequacy             
# MR5  MR2  MR1  MR4  MR3
# Correlation of (regression) scores with factors   0.97 0.97 0.96 0.98 0.95
# Multiple R square of scores with factors          0.95 0.94 0.93 0.96 0.90
# Minimum correlation of possible factor scores     0.90 0.89 0.86 0.92 0.80
# MR6
# Correlation of (regression) scores with factors   0.95
# Multiple R square of scores with factors          0.91
# Minimum correlation of possible factor scores     0.82



#Análisis de los seis índices

#Probamos primero con matrices de correlación Pearson

indices_afe <- c("indice_pc",
                 "indice_cn",
                 "indice_ep",
                 "indice_arg_a",
                 "indice_arg_b",
                 "indice_ld")

df_afe <- scale(df[,indices_afe])

resultado_indices <- analisis_exploratorio(
  df_afe,
  "Seis índices dimensionales"
)

# ====================================
#   ANÁLISIS: Seis índices dimensionales 
# Observaciones: 650 
# Variables: 6 
# ====================================
#   
#   --- KMO ---
#   Kaiser-Meyer-Olkin factor adequacy
# Call: KMO(r = R)
# Overall MSA =  0.83
# MSA for each item = 
#   indice_pc    indice_cn    indice_ep indice_arg_a indice_arg_b 
# 0.88         0.79         0.82         0.87         0.88 
# indice_ld 
# 0.83 
# 
# --- Bartlett ---
#   $chisq
# [1] 838.4863
# 
# $p.value
# [1] 5.0779e-169
# 
# $df
# [1] 15
# 
# 
# --- Análisis paralelo ---
#   Parallel analysis suggests that the number of factors =  1  and the number of components =  NA 
# 
# Número de factores recomendado: 1 
# 
# --- Solución factorial ---
#   Factor Analysis using method =  minres
# Call: fa(r = R, nfactors = numero_factores, n.obs = nrow(datos), rotate = rotacion, 
#          fm = "minres")
# Standardized loadings (pattern matrix) based upon correlation matrix
# MR1   h2   u2 com
# indice_pc    0.50 0.25 0.75   1
# indice_cn    0.76 0.58 0.42   1
# indice_ep    0.69 0.47 0.53   1
# indice_arg_a 0.46 0.21 0.79   1
# indice_arg_b 0.48 0.23 0.77   1
# indice_ld    0.66 0.43 0.57   1
# 
# MR1
# SS loadings    2.19
# Proportion Var 0.37
# 
# Mean item complexity =  1
# Test of the hypothesis that 1 factor is sufficient.
# 
# df null model =  15  with the objective function =  1.3 with Chi Square =  838.49
# df of  the model are 9  and the objective function was  0.01 
# 
# The root mean square of the residuals (RMSR) is  0.01 
# The df corrected root mean square of the residuals is  0.02 
# 
# The harmonic n.obs is  650 with the empirical chi square  4.07  with prob <  0.91 
# The total n.obs was  650  with Likelihood Chi Square =  9.63  with prob <  0.38 
# 
# Tucker Lewis Index of factoring reliability =  0.999
# RMSEA index =  0.01  and the 90 % confidence intervals are  0 0.046
# BIC =  -48.66
# Fit based upon off diagonal values = 1
# Measures of factor score adequacy             
# MR1
# Correlation of (regression) scores with factors   0.89
# Multiple R square of scores with factors          0.80
# Minimum correlation of possible factor scores     0.60



#Luego con Spearman

#Función AFE a partir de matrices Spearman

analisis_spearman <- function(datos, nombre) {
  
  datos <- na.omit(datos)
  R_spearman <- cor(datos, method = "spearman")
  
  cat("\n====================================\n")
  cat("ANÁLISIS SPEARMAN:", nombre, "\n")
  cat("Observaciones:", nrow(datos), "\n")
  cat("Variables:", ncol(datos), "\n")
  cat("====================================\n")
  
  # KMO y Bartlett
  cat("\n--- KMO ---\n")
  print(KMO(R_spearman))
  
  cat("\n--- Bartlett ---\n")
  print(cortest.bartlett(R_spearman, n = nrow(datos)))
  
  # Análisis paralelo
  cat("\n--- Análisis paralelo ---\n")
  
  paralelo <- fa.parallel(
    R_spearman,
    n.obs = nrow(datos),
    fa = "fa",
    fm = "minres",
    n.iter = 500,
    main = paste("Análisis paralelo Spearman:", nombre)
  )
  
  numero_factores <- paralelo$nfact
  
  cat("\nNúmero de factores recomendado:",
      numero_factores, "\n")
  
  # AFE con el número recomendado
  if (numero_factores >= 1) {
    
    rotacion <- if (numero_factores == 1) "none" else "oblimin"
    
    modelo <- fa(
      R_spearman,
      nfactors = numero_factores,
      n.obs = nrow(datos),
      rotate = rotacion,
      fm = "minres"
    )
    
    cat("\n--- Solución factorial ---\n")
    print(modelo)
    
  } else {
    modelo <- NULL
    cat("\nNo se recomienda retener factores.\n")
  }
  
  return(list(
    matriz = R_spearman,
    paralelo = paralelo,
    numero_factores = numero_factores,
    modelo = modelo
  ))
}

#Análisis de los 22 criterios

resultado_criterios_spearman <- analisis_spearman(
  df[, criterios],
  "22 criterios de las rúbricas"
)

# ====================================
#   ANÁLISIS SPEARMAN: 22 criterios de las rúbricas 
# Observaciones: 650 
# Variables: 22 
# ====================================
#   
#   --- KMO ---
#   Kaiser-Meyer-Olkin factor adequacy
# Call: KMO(r = R_spearman)
# Overall MSA =  0.91
# MSA for each item = 
#   18_criterio1   18_criterio_2    18_criterio3    22_criterio1 
# 0.83            0.84            0.85            0.95 
# 22_criterio2    22_criterio3    22_criterio4    22_criterio5 
# 0.95            0.95            0.96            0.96 
# 23_criterio1    23_criterio2    23_criterio3    23_criterio4 
# 0.94            0.93            0.93            0.93 
# 7_9_criterio1   7_9_criterio2   7_9_criterio3 14_16_criterio1 
# 0.87            0.80            0.83            0.91 
# 14_16_criterio2 14_16_criterio3    G1_criterio1    G1_criterio2 
# 0.81            0.84            0.92            0.92 
# G1_criterio3    G1_criterio4 
# 0.92            0.96 
# 
# --- Bartlett ---
#   $chisq
# [1] 21352.3
# 
# $p.value
# [1] 0
# 
# $df
# [1] 231
# 
# 
# --- Análisis paralelo ---
#   Parallel analysis suggests that the number of factors =  6  and the number of components =  NA 
# 
# Número de factores recomendado: 6 
# 
# --- Solución factorial ---
#   Factor Analysis using method =  minres
# Call: fa(r = R_spearman, nfactors = numero_factores, n.obs = nrow(datos), 
#          rotate = rotacion, fm = "minres")
# Standardized loadings (pattern matrix) based upon correlation matrix
# MR3   MR6   MR1   MR2   MR4   MR5   h2    u2 com
# 18_criterio1     0.00  0.02  0.00 -0.01  0.91 -0.04 0.81 0.191   1
# 18_criterio_2    0.01  0.01  0.00  0.02  0.90  0.02 0.84 0.164   1
# 18_criterio3     0.00 -0.02  0.00  0.00  0.86  0.04 0.75 0.252   1
# 22_criterio1     0.96 -0.01  0.02 -0.01  0.01  0.00 0.94 0.062   1
# 22_criterio2     0.98  0.00 -0.01  0.00  0.00  0.00 0.96 0.035   1
# 22_criterio3     0.98 -0.01  0.01  0.00  0.00  0.00 0.96 0.037   1
# 22_criterio4     0.97  0.03 -0.02  0.01  0.00 -0.01 0.95 0.052   1
# 22_criterio5     0.98 -0.01  0.01 -0.01  0.00  0.00 0.95 0.047   1
# 23_criterio1    -0.03  0.96  0.04 -0.02  0.01  0.01 0.91 0.086   1
# 23_criterio2     0.03  0.96 -0.02  0.01  0.00 -0.01 0.95 0.050   1
# 23_criterio3     0.01  0.97 -0.01  0.02 -0.01  0.00 0.96 0.044   1
# 23_criterio4     0.00  0.98  0.00  0.00  0.00  0.01 0.96 0.042   1
# 7_9_criterio1    0.03 -0.03 -0.01  0.05  0.02  0.84 0.72 0.281   1
# 7_9_criterio2    0.01 -0.01  0.00  0.02 -0.02  0.93 0.87 0.135   1
# 7_9_criterio3   -0.02  0.04  0.02 -0.06  0.01  0.88 0.79 0.214   1
# 14_16_criterio1  0.01  0.00  0.05  0.88  0.00 -0.01 0.81 0.190   1
# 14_16_criterio2 -0.01 -0.01 -0.04  0.98  0.01  0.01 0.93 0.065   1
# 14_16_criterio3  0.00  0.02  0.01  0.94 -0.01  0.00 0.90 0.096   1
# G1_criterio1     0.00 -0.02  0.97 -0.02  0.03 -0.03 0.91 0.087   1
# G1_criterio2    -0.01  0.02  0.93  0.03  0.02  0.04 0.92 0.085   1
# G1_criterio3     0.01 -0.01  0.95  0.00  0.01  0.01 0.92 0.085   1
# G1_criterio4     0.01  0.02  0.89  0.01 -0.06 -0.01 0.79 0.209   1
# 
# MR3  MR6  MR1  MR2  MR4  MR5
# SS loadings           4.78 3.78 3.53 2.65 2.39 2.37
# Proportion Var        0.22 0.17 0.16 0.12 0.11 0.11
# Cumulative Var        0.22 0.39 0.55 0.67 0.78 0.89
# Proportion Explained  0.25 0.19 0.18 0.14 0.12 0.12
# Cumulative Proportion 0.25 0.44 0.62 0.76 0.88 1.00
# 
# With factor correlations of 
# MR3  MR6  MR1  MR2  MR4  MR5
# MR3 1.00 0.55 0.55 0.34 0.36 0.37
# MR6 0.55 1.00 0.49 0.32 0.32 0.32
# MR1 0.55 0.49 1.00 0.35 0.34 0.25
# MR2 0.34 0.32 0.35 1.00 0.28 0.21
# MR4 0.36 0.32 0.34 0.28 1.00 0.29
# MR5 0.37 0.32 0.25 0.21 0.29 1.00
# 
# Mean item complexity =  1
# Test of the hypothesis that 6 factors are sufficient.
# 
# df null model =  231  with the objective function =  33.32 with Chi Square =  21352.3
# df of  the model are 114  and the objective function was  0.67 
# 
# The root mean square of the residuals (RMSR) is  0 
# The df corrected root mean square of the residuals is  0.01 
# 
# The harmonic n.obs is  650 with the empirical chi square  6.92  with prob <  1 
# The total n.obs was  650  with Likelihood Chi Square =  429.66  with prob <  3.8e-38 
# 
# Tucker Lewis Index of factoring reliability =  0.97
# RMSEA index =  0.065  and the 90 % confidence intervals are  0.059 0.072
# BIC =  -308.72
# Fit based upon off diagonal values = 1
# Measures of factor score adequacy             
# MR3  MR6  MR1  MR2  MR4
# Correlation of (regression) scores with factors   0.97 0.98 0.96 0.98 0.94
# Multiple R square of scores with factors          0.95 0.96 0.92 0.96 0.88
# Minimum correlation of possible factor scores     0.90 0.91 0.85 0.92 0.76
# MR5
# Correlation of (regression) scores with factors   0.94
# Multiple R square of scores with factors          0.89
# Minimum correlation of possible factor scores     0.79


#Ambos análisis arrojan 6 factores


#Análisis de los seis índices

resultado_indices_spearman <- analisis_spearman(
  df_afe,
  "Seis índices dimensionales"
)

# ====================================
#   ANÁLISIS SPEARMAN: Seis índices dimensionales 
# Observaciones: 650 
# Variables: 6 
# ====================================
#   
#   --- KMO ---
#   Kaiser-Meyer-Olkin factor adequacy
# Call: KMO(r = R_spearman)
# Overall MSA =  0.82
# MSA for each item = 
#   indice_pc    indice_cn    indice_ep indice_arg_a indice_arg_b 
# 0.86         0.79         0.82         0.84         0.88 
# indice_ld 
# 0.81 
# 
# --- Bartlett ---
#   $chisq
# [1] 843.802
# 
# $p.value
# [1] 3.708475e-170
# 
# $df
# [1] 15
# 
# 
# --- Análisis paralelo ---
#   Parallel analysis suggests that the number of factors =  2  and the number of components =  NA 
# 
# Número de factores recomendado: 2 
# 
# --- Solución factorial ---
#   Factor Analysis using method =  minres
# Call: fa(r = R_spearman, nfactors = numero_factores, n.obs = nrow(datos), 
#          rotate = rotacion, fm = "minres")
# Standardized loadings (pattern matrix) based upon correlation matrix
# MR2   MR1   h2    u2 com
# indice_pc    0.41  0.13 0.23 0.767 1.2
# indice_cn    0.72  0.06 0.56 0.438 1.0
# indice_ep    0.67  0.01 0.46 0.539 1.0
# indice_arg_a 0.00  0.96 0.92 0.075 1.0
# indice_arg_b 0.45  0.05 0.22 0.779 1.0
# indice_ld    0.75 -0.08 0.51 0.487 1.0
# 
# MR2  MR1
# SS loadings           1.93 0.98
# Proportion Var        0.32 0.16
# Cumulative Var        0.32 0.49
# Proportion Explained  0.66 0.34
# Cumulative Proportion 0.66 1.00
# 
# With factor correlations of 
# MR2  MR1
# MR2 1.00 0.45
# MR1 0.45 1.00
# 
# Mean item complexity =  1
# Test of the hypothesis that 2 factors are sufficient.
# 
# df null model =  15  with the objective function =  1.31 with Chi Square =  843.8
# df of  the model are 4  and the objective function was  0.01 
# 
# The root mean square of the residuals (RMSR) is  0.01 
# The df corrected root mean square of the residuals is  0.02 
# 
# The harmonic n.obs is  650 with the empirical chi square  2.26  with prob <  0.69 
# The total n.obs was  650  with Likelihood Chi Square =  5.35  with prob <  0.25 
# 
# Tucker Lewis Index of factoring reliability =  0.994
# RMSEA index =  0.023  and the 90 % confidence intervals are  0 0.067
# BIC =  -20.56
# Fit based upon off diagonal values = 1
# Measures of factor score adequacy             
# MR2  MR1
# Correlation of (regression) scores with factors   0.84 0.92
# Multiple R square of scores with factors          0.71 0.85
# Minimum correlation of possible factor scores     0.43 0.70



#Encontramos inconsistencia en número de factores sugeridos. Pearson: 1,
#Spearman: 2.

#Descartamos la idea de concentrar las habilidades en una habilidad
#global.



##Creamos la tabla para reportar los resultados de estos AFE's.
#Esta vez sin la función, debido al formato especial de combinaciones
#de celdas.

tabla_afe <- data.frame(
  Analisis = c("Criterios (22)", "Índices (6)"),
  N = c(650, 650),
  Pearson_factores = c(6, 1),
  Pearson_KMO = c(0.91, 0.83),
  Pearson_Bartlett = c("20887.59 (231)", "838.49 (15)"),
  Pearson_p = c("< 0.001", "< 0.001"),
  Pearson_varianza = c("89%", "37%"),
  Spearman_factores = c(6, 2),
  Spearman_KMO = c(0.91, 0.82),
  Spearman_Bartlett = c("21352.30 (231)", "843.80 (15)"),
  Spearman_p = c("< 0.001", "< 0.001"),
  Spearman_varianza = c("89%", "49%"),
  check.names = FALSE
)

anchos_5 <- c(0.78, 0.39, 0.68, 0.5, 0.9, 0.59, 
              0.63, 0.68, 0.5, 0.9, 0.59, 0.63)

borde_5 <- fp_border(color = "#555555", width = 1.2)

tabla_5 <- flextable(tabla_afe) |>
  set_header_labels(
    Analisis = "Análisis factorial",
    N = "N",
    Pearson_factores = "Factores sugeridos",
    Pearson_KMO = "KMO",
    Pearson_Bartlett = "Bartlett (χ²; gl)",
    Pearson_p = "p",
    Pearson_varianza = "Varianza explicada",
    Spearman_factores = "Factores sugeridos",
    Spearman_KMO = "KMO",
    Spearman_Bartlett = "Bartlett (χ²; gl)",
    Spearman_p = "p",
    Spearman_varianza = "Varianza explicada"
  ) |>
  add_header_row(
    values = c("", "Pearson", "Spearman"),
    colwidths = c(2, 5, 5)
  ) |>
  theme_booktabs() |>
  bold(part = "header") |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 9, part = "all") |>
  color(color = "#000000", part = "all") |>
  align(align = "center", part = "all") |>
  align(j = 1, align = "left", part = "body") |>
  valign(valign = "center", part = "all") |>
  padding(padding.top = 4, padding.bottom = 4, padding.left = 4, padding.right = 4, part = "all") |>
  border_remove() |>
  hline_top(border = borde_5, part = "header") |>
  hline_bottom(border = borde_5, part = "header") |>
  hline(i = nrow(tabla_afe), border = borde_5, part = "body") |>
  width(j = seq_along(anchos_5), width = anchos_5) |>
  set_table_properties(layout = "fixed", align = "center")

nota_5 <- fpar(ftext(paste0(
  "Nota. El número de factores sugeridos se determinó mediante análisis paralelo. ",
  "KMO = medida de adecuación muestral; Bartlett = prueba de esfericidad ",
  "(se presenta el estadístico χ² y los grados de libertad). ",
  "La varianza explicada corresponde a la solución factorial retenida."),
  prop = fp_text(font.family = "Garamond", 
  font.size = 10,
  color = "#000000")),
  fp_p = fp_par(text.align = "justify")
)

doc <- read_docx() |>
  body_add_flextable(value = tabla_5) |>
  body_add_fpar(value = nota_5) |>
  print(target = "../Figures/Tabla_5.docx")




### 5. Revisión distribuciones índices

##Pensamiento crítico

ggplot(df, aes(x = indice_pc)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Pensamiento Crítico",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en el 1.0, y un poco menos en el 2.0.


##Construcción de una Narrativa

ggplot(df, aes(x = indice_cn)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Construcción de una Narrativa",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en 0, luego con menos frecuencia en 1, 2 y 3


##Elaboración de Propuestas

ggplot(df, aes(x = indice_ep)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Elaboración de Propuestas",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en 0, luego frecuencia menor en 1 y 2.


##Argumentación A

ggplot(df, aes(x = indice_arg_a)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Argumentación A",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en 1, menor en 2, luego en 0 y en 3.


##Argumentación B

ggplot(df, aes(x = indice_arg_b)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Argumentación B",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en 1, luego en 0, 2 y 3.


##Argumentación

ggplot(df, aes(x = indice_arg)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Argumentación",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en el 1, con otras concentraciones menores alrededor en 
#0,7, y 1,5.


##Lectura de Datos

ggplot(df, aes(x = indice_ld)) +
  geom_histogram(
    bins = 20
  ) +
  labs(
    title = "Distribución del Desempeño en Lectura de Datos",
    x = "Puntaje",
    y = "Número de Estudiantes"
  ) +
  theme_minimal()

#Concentración en 0 y 1, muy descendiente luego


##5.1 Figuras 1a-1f de distribuciones y boxplot por Institución 
#y habilidad.

nombres_dim <- c(
  indice_pc    = "Pensamiento Crítico",
  indice_cn    = "Construcción de una Narrativa",
  indice_ep    = "Elaboración de Propuestas",
  indice_arg_a = "Argumentación A",
  indice_arg_b = "Argumentación B",
  indice_ld    = "Lectura de Datos"
)

dimensiones_03 <- c("indice_pc", "indice_cn", "indice_ep")

colores_instituciones <- c(
  "IS"  = "#1b9e77",
  "IB"  = "#d95f02",
  "IGU" = "#7570b3",
  "IT"  = "#e7298a",
  "IA"  = "#66a61e",
  "IR"  = "#e6ab02",
  "IGI" = "#a6761d"
)

color_media <- "#245A81"

df$institucion_factor <- as.factor(df$institucion_e)

#Función para construir cada panel institucional

crear_panel_institucion <- function(datos, institucion,
                                    limite_x, max_frecuencia) {
  
  datos_inst <- datos %>%
    dplyr::filter(institucion_factor == institucion)
  
  n_inst <- nrow(datos_inst)
  media_inst <- mean(datos_inst$puntaje, na.rm = TRUE)
  color_inst <- colores_instituciones[[as.character(institucion)]]
  
  # Histograma: frecuencias absolutas y escala vertical común
  p_hist <- ggplot(datos_inst, aes(x = puntaje)) +
    geom_histogram(
      binwidth = 0.25,
      boundary = 0,
      closed = "left",
      fill = color_inst,
      color = "white"
    ) +
    geom_vline(
      xintercept = media_inst,
      color = color_inst,
      linetype = "dashed",
      linewidth = 0.8
    ) +
    scale_x_continuous(
      breaks = seq(0, limite_x, by = 0.5)
    ) +
    scale_y_continuous(
      limits = c(0, max_frecuencia),
      expand = expansion(mult = c(0, 0.03))
    ) +
    coord_cartesian(xlim = c(0, limite_x)) +
    labs(
      title = paste0(institucion, " (n=", n_inst, ")"),
      x = "Puntaje",
      y = "Número de estudiantes"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 11,
        hjust = 0.5
      ),
      axis.title.x = element_text(
        face = "bold",
        size = 11
      ),
      axis.title.y = element_text(
        face = "bold",
        size = 10
      ),
      axis.text.x = element_text(size = 8),
      axis.text.y = element_text(size = 8),
      panel.grid.minor = element_blank(),
      plot.margin = margin(4, 5, 0, 5)
    )
  
  # Boxplot: sin etiquetas ni título del eje X
  p_box <- ggplot(datos_inst, aes(x = puntaje, y = 1)) +
    geom_boxplot(
      orientation = "y",
      width = 0.45,
      fill = color_inst,
      color = color_inst,
      alpha = 0.65,
      outlier.size = 1
    ) +
    geom_vline(
      xintercept = media_inst,
      color = color_inst,
      linetype = "dashed",
      linewidth = 0.8
    ) +
    annotate(
      "label",
      x = media_inst,
      y = 1.42,
      label = paste0("M = ", sprintf("%.2f", media_inst)),
      color = color_media,
      fontface = "bold",
      size = 3.2,
      fill = "white",
      label.size = 0.3,
      label.padding = grid::unit(0.12, "lines")
    ) +
    scale_x_continuous(
      breaks = seq(0, limite_x, by = 0.5)
    ) +
    coord_cartesian(
      xlim = c(0, limite_x),
      ylim = c(0.7, 1.65),
      clip = "off"
    ) +
    labs(x = NULL, y = NULL) +
    theme_minimal() +
    theme(
      axis.title.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      plot.margin = margin(0, 5, 5, 5)
    )
  
  p_hist / p_box +
    plot_layout(heights = c(3, 1.5))
}

#Función para las seis competencias específicas

crear_y_guardar_distribucion <- function(variable) {
  
  datos <- df %>%
    dplyr::mutate(
      institucion_factor = as.character(institucion_factor),
      puntaje = .data[[variable]]
    ) %>%
    dplyr::filter(
      !is.na(puntaje),
      !is.na(institucion_factor)
    )
  
  limite_x <- if (variable %in% dimensiones_03) 3 else 4
  
  resumen <- datos %>%
    dplyr::group_by(institucion_factor) %>%
    dplyr::summarise(
      media = mean(puntaje, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(media), institucion_factor)
  
  instituciones <- resumen$institucion_factor
  
  # Frecuencia máxima común entre instituciones
  max_frecuencia <- max(
    vapply(
      instituciones,
      function(inst) {
        datos_inst <- datos %>%
          dplyr::filter(institucion_factor == inst)
        
        max(
          hist(
            datos_inst$puntaje,
            breaks = seq(0, limite_x, by = 0.25),
            plot = FALSE,
            include.lowest = TRUE,
            right = FALSE
          )$counts
        )
      },
      numeric(1)
    )
  )
  
  graficos_institucion <- lapply(
    instituciones,
    function(inst) {
      crear_panel_institucion(
        datos = datos,
        institucion = inst,
        limite_x = limite_x,
        max_frecuencia = max_frecuencia
      )
    }
  )
  
  grafica_final <- patchwork::wrap_plots(
    graficos_institucion,
    ncol = 4
  ) +
    patchwork::plot_annotation(
      title = nombres_dim[[variable]],
      theme = theme(
        plot.title = element_text(
          face = "bold",
          size = 17,
          hjust = 0.5
        )
      )
    )
  
  archivo <- paste0("../Figures/", variable, "_distribucion.png")
  
  ggsave(
    filename = archivo,
    plot = grafica_final,
    width = 14,
    height = 10,
    units = "in",
    dpi = 300,
    bg = "white",
    device = "png"
  )
  
  invisible(archivo)
}

#Generamos los seis archivos PNG

for (variable in names(nombres_dim)) {
  crear_y_guardar_distribucion(variable)
}




### 6. Correlaciones entre habilidades usando índices

global_vars_ponderacion <- c(
  "indice_pc",
  "indice_cn",
  "indice_ep",
  "indice_arg_a",
  "indice_arg_b",
  "indice_ld"
)

df_global <- df[complete.cases(df[, global_vars_ponderacion]), global_vars_ponderacion]

matriz_cor <- cor(df_global, method = "pearson")

round(matriz_cor, 3)

# indice_pc indice_cn indice_ep indice_arg_a indice_arg_b
# indice_pc        1.000     0.362     0.336        0.267        0.273
# indice_cn        0.362     1.000     0.545        0.366        0.343
# indice_ep        0.336     0.545     1.000        0.310        0.321
# indice_arg_a     0.267     0.366     0.310        1.000        0.224
# indice_arg_b     0.273     0.343     0.321        0.224        1.000
# indice_ld        0.326     0.512     0.456        0.265        0.341
# indice_ld
# indice_pc        0.326
# indice_cn        0.512
# indice_ep        0.456
# indice_arg_a     0.265
# indice_arg_b     0.341
# indice_ld        1.000


#Como se puede observar, los índices parecen estar correlacionados entre sí, 
#pero ninguno posee una correlación superior a 0.6.




### 7. Análisis de Alpha de Cronbach para los 6 índices

alpha_result <- alpha(df[,c(
  "indice_pc",
  "indice_cn",
  "indice_ep",
  "indice_arg_a_escala",
  "indice_arg_b_escala",
  "indice_ld_escala"
)])

alpha_result #0.76




### 8. Análisis de clusters y perfiles


## 8.1. Clusters por desempeño.

#Decisión de número de clusters óptimo

#Primero estandarizamos los índices

global_vars_ponderacion_esc <- c(
  "indice_pc",
  "indice_cn",
  "indice_ep",
  "indice_arg_a_escala",
  "indice_arg_b_escala",
  "indice_ld_escala"
)

df_global_esc <- df[complete.cases(df[, global_vars_ponderacion_esc]), 
                    global_vars_ponderacion_esc]

df_global_std <- scale(df_global_esc)

# Método Codo
set.seed(666)
grafica_codo <- fviz_nbclust(df_global_std, kmeans, method = "wss")
grafica_codo

ggsave(filename = "../Figures/grafica_codo.png",
  plot = grafica_codo,
  width = 14,
  height = 10,
  units = "in",
  dpi = 300,
  bg = "white",
  device = "png"
)

#Descendiente, 1 muy alto, luego 2, y empieza a bajar desde ahí.

# Método Silueta
set.seed(666)
grafica_silhouette <- fviz_nbclust(df_global_std, kmeans, method = "silhouette")
grafica_silhouette

ggsave(filename = "../Figures/grafica_silhouette.png",
       plot = grafica_silhouette,
       width = 14,
       height = 10,
       units = "in",
       dpi = 300,
       bg = "white",
       device = "png"
)

#Recomienda 2 clusters, el segundo mejor es 3, luego 4, 5, 8, 6, 
#10, 7 y 9.

#Establecemos tres niveles de análisis, de acuerdo al mejor número 
#de clusters sugeridos previamente

set.seed(666)
km2 <- kmeans(df_global_std, centers = 2, nstart = 100)
set.seed(666)
km3 <- kmeans(df_global_std, centers = 3, nstart = 100)
set.seed(627)
km4 <- kmeans(df_global_std, centers = 4, nstart = 100)

#Revisamos la distribución de estudiantes por cluster, para cada nivel de análisis

table(km2$cluster)
# 1   2 
# 269 381 
table(km3$cluster)
# 1   2   3 
# 141 288 221 
table(km4$cluster)
# 1   2   3   4 
# 126 228 135 161 


#Imprimimos los promedios de cada cluster, por nivel de análisis.

round(km2$centers, 2)
# indice_pc indice_cn indice_ep indice_arg_a_escala indice_arg_b_escala
# 1      0.52      0.83      0.75                0.57                0.52
# 2     -0.37     -0.59     -0.53               -0.40               -0.37
# indice_ld_escala
# 1      0.66
# 2     -0.46
round(km3$centers, 2)
# indice_pc indice_cn indice_ep indice_arg_a_escala indice_arg_b_escala
# 1      0.85      1.02      0.91                1.11                0.95
# 2     -0.04      0.27      0.25               -0.26               -0.05
# 3     -0.48     -1.01     -0.91               -0.37               -0.54
# indice_ld_escala
# 1             0.94
# 2             0.17
# 3            -0.82
round(km4$centers, 2)
# indice_pc indice_cn indice_ep indice_arg_a_escala indice_arg_b_escala
# 1      1.00      1.06      0.92                1.08                1.01
# 2     -0.24      0.50      0.43               -0.04               -0.20
# 3      0.32     -0.60     -0.48               -0.52                0.37
# 4     -0.71     -1.03     -0.93               -0.36               -0.82
# indice_ld_escala
# 1             1.03
# 2             0.18
# 3            -0.12
# 4            -0.96


#Vemos los perfiles de cada cluster, por nivel de análisis

pbg(data = df_global_std, group = as.factor(km2$cluster), original.names = TRUE, profile.plot = TRUE)
pbg(data = df_global_std, group = as.factor(km3$cluster), original.names = TRUE, profile.plot = TRUE)
pbg(data = df_global_std, group = as.factor(km4$cluster), original.names = TRUE, profile.plot = TRUE)

##Análisis: 1. Dividiendo la muestra en 2 y 3 clusters, existe cierto
#paralelismo. 2. El nivel de análisis de 4 clusters representa el mejor
# balance entre no paralelismo, y distribución entre clusters (1:104,
# 2: 234, 3:118 y 4:194). 3. El análisis de 2 clusters muestra el mejor
#ajuste, pero el de 4 puede dar una información complementaria interesante.

#Guardamos los valores del nivel de análisis para 2 y 4 clusters.

df$perfiles_2 <- as.factor(km2$cluster)
df$perfiles_4 <- as.factor(km4$cluster)


## 8.2. MANOVA y Análisis de Perfiles por Institución, sexo, 
#grado y docente

#Agrupamos las variables aún no factorizadas como factores

df$grado_factor <- as.factor(df$grado_e)
df$sexo_factor <- as.factor(df$sexo_e)
df$docente_factor <- as.factor(df$Llave_profes)

# Función para correr los dos pasos del análisis (MANOVA/Perfiles)

run_group_analysis <- function(group_var_name) {
  cat("\n========================================\n")
  cat("ANÁLISIS PARA:", group_var_name, "\n")
  cat("========================================\n")
  
  # 1. Vemos tamaño de muestra por grupo
  print(table(df[[group_var_name]]))
  
  # 2. MANOVA
  fmla <- as.formula(paste("as.matrix(df_global_std) ~", group_var_name))
  fit <- manova(fmla, data = df)
  manova_sum <- summary(fit, test = "Pillai")
  print(manova_sum)
  
  # 3. Análisis de Perfiles
  prof <- pbg(data = df_global_std, group = df[[group_var_name]], original.names = TRUE, profile.plot = TRUE)
  prof_sum <- summary(prof)
  print(prof_sum)
  
  # Devolvemos ambos resultados en una lista ordenada
  return(list(
    manova = manova_sum,
    profile = prof_sum
  ))
}


grado_manova <- run_group_analysis("grado_factor")

#Positivo (0.035) y significativo (p-v: 0.00078). El perfil no se cruza.
#Noveno es claramente superior a octavo, en todas las habilidades.
#Hay algunas instituciones que solo tienen resultados para un grado de
#estudiantes. Por ello, manejaremos este resultado con cautela...
#conviene hacer un análisis de institución controlando por grado.
#Si el resultado se mantiene, podemos decir que hay dos perfiles
#de desempeño bastante diferenciados, uno de octavo inferior y uno
#de noveno superior.

sexo_manova <- run_group_analysis("sexo_factor")

#Positivo (0.0087) pero NO significativo (p-v: 0.46). Con esto descartamos
#diferencias significativas entre sexos.

institucion_manova <- run_group_analysis("institucion_factor")

#Positivo (0.28) y muy significativo (p-v: 2.2e-16). Los perfiles de las
#Instituciones también son bastante variadas, con cruces interesantes y
#sin paralelismos. Solo IGI es muy superior en todas las habilidades, lo
#cual es importante, pues tiene un número importante de etudiantes (98). 
#El resto posee perfiles muy variados.

docente_manova <- run_group_analysis("docente_factor")

#Positivo (0.37) y muy significativo (p-v: 2.2e-16). Perfiles diversos,
#que se cruzan. Sin embargo, viendo cada docente, vemos que hay varios
#colegios en los que solo participó un docente por grado. IGI, por ej.
#solo tiene un docente de 9no, cuyo perfil es curiosamente similar al
#perfil de la institución. Por esta razón, cabe dudar que la variable
#docente esté anidada en grado, y que grado esté anidada en institución.
#Además, hay una gran disparidad en número de estudiantes (IT-9 = 18, 
#e IA-9 = 140), lo cual haría una comparación algo bastante difícil.


##Hay algunos colegios que solo evalúan 8vo y otros solo 9no, por ello,
#los hallazgos de grado_factor pueden estar anidados en la variable de
#Institución. Corremos un modelo controlando por ambas, para ver si la
#diferencia por grado se mantiene una vez controlamos por institución.

fit_both <- manova(as.matrix(df_global_std) ~ institucion_factor + grado_factor, data = df)
institucion_docente_manova <- summary(fit_both, test = "Pillai")

#                       Df   Pillai approx F num Df den Df    Pr(>F)    
# institucion_factor    6 0.293784   5.5089     36   3852 < 2.2e-16 ***
# grado_factor          1 0.051281   5.7386      6    637 7.901e-06 ***
#   Residuals         642                                              
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


#La diferencia se mantiene, incluso crece (0.051, p-v: 7.901e-06).


##Hacemos lo mismo pero esta vez con grados controlando por docente.

fit_both_2 <- manova(as.matrix(df_global_std) ~ grado_factor + docente_factor, data = df)
summary(fit_both_2, test = "Pillai")

#Positiva (0.39) y significativa (p-v: 0.0002719). Sin embargo, 
#analizar por docente puede ser demasiado granular y poco informativo.




###9. Tablas y figuras restantes

## Tabla 6: Desempeño promedio por habilidad

indices_escala <- c(
  "indice_pc",
  "indice_cn",
  "indice_ep",
  "indice_arg_a_escala",
  "indice_arg_b_escala",
  "indice_ld_escala"
)

nombres <- c(
  "Pensamiento Crítico",
  "Construción de una Narrativa",
  "Elaboración de Propuestas",
  "Argumentación A*",
  "Argumentación B*",
  "Lectura de Datos*"
)

desc <- psych::describe(
  df[,indices_escala]
)

tabla_habilidad <- data.frame(
  Variable = nombres,
  Media = round(desc$mean,2),
  `Desv. Est.` = round(desc$sd,2),
  `Mín.` = round(desc$min,2),
  `Máx.` = round(desc$max,2),
  `Estudiantes con Puntaje 0` = sapply(
    df[,indices_escala],
    function(x) sum(x==0, na.rm=TRUE)),
  N = desc$n,
  check.names = FALSE)

row.names(tabla_habilidad) <- NULL

#Creamos y exportamos tabla.

anchos_6 = c(2.2, 0.7, 0.98, 0.5, 0.5, 1.2, 0.6)

tabla_6 <- formatear_tabla(datos = tabla_habilidad,
                           anchos = anchos_6,
                           tamaño = 12)

nota_6 <- paste("*Variables escaladas de un puntaje 0-4 a un puntaje 0-3
                para comparabilidad. ")

exportar_tabla_word(
  tabla = tabla_6,
  nota = nota_6,
  tamaño = 10,
  archivo = "../Figures/Tabla_6.docx"
)


## Tabla 7: Desempeño Escuelas Normales vs. No normales

tabla_normal <- df %>%
  group_by(escuela_normal) %>%
  summarise(
    
    N = n(),
    
    `Pensamiento Crítico` =
      mean(indice_pc, na.rm=T),
    
    `Construcción de una Narrativa` =
      mean(indice_cn, na.rm=T),
    
    `Elaboración de Propuestas` =
      mean(indice_ep, na.rm=T),
    
    `Argumentación A***` =
      mean(indice_arg_a_escala, na.rm=T),
    
    `Argumentación B***` =
      mean(indice_arg_b_escala, na.rm=T),
    
    `Lectura de Datos***` =
      mean(indice_ld_escala, na.rm=T)
    
  ) %>%
  mutate(
    across(
      where(is.numeric),
      ~round(.x,2)
    )
  ) %>%
  mutate(escuela_normal = ifelse(escuela_normal=="No normal", 
                "C. Acade*",
                "Esc. Normal**")
         )

tabla_normal <- tabla_normal |> dplyr::rename(
  `Tipo de Institución` = escuela_normal)

#Creamos y exportamos tabla.

anchos_7 = c(0.78, 0.3, 0.86, 0.98, 1, 1, 1, 0.86)

tabla_7 <- formatear_tabla(datos = tabla_normal,
                           anchos = anchos_7,
                           tamaño = 8)

nota_7 <- paste("*Colegios de Bachillerato Académico. 
                **Escuela Normal Superior. 
                ***Habilidades en escala 0-3 para comparabilidad 
                (escala original 0-4).")

exportar_tabla_word(
  tabla = tabla_7,
  nota = nota_7,
  tamaño = 8,
  archivo = "../Figures/Tabla_7.docx"
)


## Tabla 8: Desempeño promedio por institución


tabla_institucion <- df %>%
  group_by(institucion_e) %>%
  summarise(
    
    N = n(),
    
    `Pensamiento Crítico` = mean(indice_pc, na.rm=T),
    `Construcción de una Narrativa` = mean(indice_cn, na.rm=T),
    `Elaboración de Propuestas` = mean(indice_ep, na.rm=T),
    `Argumentación A*` = mean(indice_arg_a_escala, na.rm=T),
    `Argumentación B*` = mean(indice_arg_b_escala, na.rm=T),
    `Lectura de Datos*` = mean(indice_ld_escala, na.rm=T),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    across(
      where(is.numeric),
      ~round(.x,2)
    )
  )

tabla_institucion <- tabla_institucion |> dplyr::rename(
  Institución = institucion_e)

#Creamos y exportamos tabla.

anchos_8 = c(0.71, 0.32, 0.82, 1, 1, 0.98, 0.98, 0.71)

tabla_8 <- formatear_tabla(datos = tabla_institucion,
                           anchos = anchos_8,
                           tamaño = 10)

nota_8 <- paste("*Variables escaladas de un puntaje 0-4 a 0-3 
                para comparabilidad.")

exportar_tabla_word(
  tabla = tabla_8,
  nota = nota_8,
  tamaño = 9,
  archivo = "../Figures/Tabla_8.docx"
)


## Tabla 9: Tabla de Conglomerados por Desempeño

tabla_conglomerados <- df %>%
  select(indice_pc, indice_cn, indice_ep, indice_arg_a_escala, 
         indice_arg_b_escala, indice_ld_escala) %>%
  mutate(Conglomerado = df$perfiles_4) %>%
  group_by(Conglomerado) %>%
  summarise(
    n = n(),
    across(-n, ~ sprintf("%.2f (%.2f)", 
                         mean(.x, na.rm = TRUE), 
                         sd(.x, na.rm = TRUE)))
  )

tabla_conglomerados <- tabla_conglomerados %>%
  dplyr::rename(
    `N` = n,
    `Pensamiento Crítico` = indice_pc,
    `Construcción de una Narrativa` = indice_cn,
    `Elaboración de Propuestas` = indice_ep,
    `Argumentación A*` = indice_arg_a_escala,
    `Argumentación B*` = indice_arg_b_escala,
    `Lectura de Datos*` = indice_ld_escala
  )

#Creamos y exportamos tabla.

anchos_9 = c(1.1, 0.45, 0.8, 0.9, 0.8, 0.98, 0.98, 0.8)

tabla_9 <- formatear_tabla(datos = tabla_conglomerados,
                           anchos = anchos_9,
                           tamaño = 9)

nota_9 <- paste("Nota: Puntajes expresados como promedios de desempeño. 
                *Habilidades en escala 0-3 (escala inicial 0-4).")

exportar_tabla_word(
  tabla = tabla_9,
  nota = nota_9,
  tamaño = 9,
  archivo = "../Figures/Tabla_9.docx"
)


## Tabla 10: Resumen Resultados MANOVA

tabla_resumen <- data.frame(
  Factor = c(
    "Sexo",
    "Grado Escolar (Modelo Simple)",
    "Grado Escolar (Controlado por Institución)",
    "Institución Educativa",
    "Docente"
  ),
  Grupos = c(
    "F (363), M (287)",
    "8° (278), 9° (372)",
    "8° (278), 9° (372)",
    "7 Instituciones (N = 19 a 134)",
    "10 Grupos (N = 8 a 134)"
  ),
  Pillai = c(
    round(sexo_manova$manova$stats[3], 6),
    round(grado_manova$manova$stats[3], 6),
    round(institucion_docente_manova$stats[5],6),
    round(institucion_manova$manova$stats[3], 6),
    round(docente_manova$manova$stats[3], 6)
  ),
  `F_aprox (paralelismo)` = c(
    paste0(round(sexo_manova$profile$`Ho: Profiles are parallel`$Approx.F[2], 3),
          " (", sexo_manova$profile$`Ho: Profiles are parallel`$num.df[2],
          ", ", sexo_manova$profile$`Ho: Profiles are parallel`$den.df[2],
          ")"),
    paste0(round(grado_manova$profile$`Ho: Profiles are parallel`$Approx.F[2], 3),
           " (", grado_manova$profile$`Ho: Profiles are parallel`$num.df[2],
           ", ", grado_manova$profile$`Ho: Profiles are parallel`$den.df[2],
           ")"),
    "—",
    paste0(round(institucion_manova$profile$`Ho: Profiles are parallel`$Approx.F[2], 3),
           " (", institucion_manova$profile$`Ho: Profiles are parallel`$num.df[2],
           ", ", institucion_manova$profile$`Ho: Profiles are parallel`$den.df[2],
           ")"),
    paste0(round(docente_manova$profile$`Ho: Profiles are parallel`$Approx.F[2], 3),
           " (", docente_manova$profile$`Ho: Profiles are parallel`$num.df[2],
           ", ", docente_manova$profile$`Ho: Profiles are parallel`$den.df[2],
           ")")
  ),
  p_MANOVA = c(
    round(sexo_manova$manova$stats[11],4),
    sprintf("%.4f", grado_manova$manova$stats[11]),
    sprintf("%.7f",institucion_docente_manova$stats[17]),
    "< 0.0001",
    "< 0.0001"
  ),
  p_Paralelismo = c(
    round(sexo_manova$profile$`Ho: Profiles are parallel`$p.value [1], 4),
    round(grado_manova$profile$`Ho: Profiles are parallel`$p.value [1], 4),
    "—",
    "< 0.0001",
    "< 0.0001"
  ),
  p_Niveles = c(
    round(sexo_manova$profile$`Ho: Profiles have equal levels`[[1]][1, "Pr(>F)"], 3),
    sprintf("%.6f",grado_manova$profile$`Ho: Profiles have equal levels`[[1]][1, "Pr(>F)"]),
    "—",
    "< 0.0001",
    "< 0.0001"
  )
)

#Creamos y exportamos tabla.

anchos_10 = c(1.8, 0.95, 0.7, 1.35, 0.9, 0.9, 0.7)

tabla_10 <- formatear_tabla(datos = tabla_resumen,
                           anchos = anchos_10,
                           tamaño = 9)

nota_10 <- paste(
  "Nota. Pillai y p_MANOVA corresponden a la prueba MANOVA del efecto",
  "multivariado de cada factor sobre los índices de desempeño.",
  "Para el grado escolar controlado por institución, estos valores",
  "provienen del modelo ajustado que incluye ambos factores.",
  "F_aprox (paralelismo), p_Paralelismo y p_Niveles corresponden",
  "a las pruebas de perfiles de pbg(): la primera evalúa si los",
  "perfiles son paralelos y la segunda si presentan niveles iguales.",
  "Estas pruebas no se reportan para el modelo ajustado de grado escolar.",
  "Los grupos por docente corresponden a asignaciones específicas",
  "de institución y grado (había casos donde había un docente por grado",
  "en cada colegio participante), e incluyen cohortes pequeñas en la",
  "institución IT (IT-8, n = 11; IT-9, n = 8). Por ello, sus resultados",
  "deben leerse de forma exploratoria y acoplada al efecto institucional."
)

exportar_tabla_word(
  tabla = tabla_10,
  nota = nota_10,
  tamaño = 8,
  archivo = "../Figures/Tabla_10.docx"
)

#Figura 2. Perfiles de Desempeño por Habilidades

# Diccionario de nombres reales para el eje X
nombres_dimensiones <- c(
  "indice_pc"         = "Pensamiento\nCrítico",
  "indice_cn"         = "Construcción\nde\nuna\nNarrativa",
  "indice_ep"         = "Elaboración\nde Propuestas",
  "indice_arg_a_escala" = "Argumentación A",
  "indice_arg_b_escala" = "Argumentación B",
  "indice_ld_escala"  = "Lectura\nde\nde Datos"
)

orden_vars <- names(nombres_dimensiones)

# 1. Preparar la tabla de promedios por clúster en formato largo
datos_perfiles <- as.data.frame(km4$centers) %>%
  mutate(Perfil = factor(1:4, labels = c(
    "Perfil 1: Alto General (19.3%)",
    "Perfil 2: Alto General / Medio PC y Arg B (35.0%)",
    "Perfil 3: Medio General / Alto PC y Arg B (20.7%)",
    "Perfil 4: Bajo General / Medio Arg A (24.7%)"
  ))) %>%
  pivot_longer(cols = all_of(orden_vars), names_to = "Dimension", values_to = "Puntaje_Z") %>%
  mutate(Dimension = factor(Dimension, levels = orden_vars, labels = nombres_dimensiones))

# 2. Graficar
grafica_clusters_estudiantes <- ggplot(
  datos_perfiles, aes(x = Dimension, y = Puntaje_Z, group = Perfil, color = Perfil, shape = Perfil)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3.2) +
  scale_color_manual(values = c("#1b9e77", "#377eb8", "#e6ab02", "#d95f02")) +
  labs(
    title = "Perfiles de Desempeño Estudiantil por Habilidades",
    subtitle = "Puntajes Estandarizados (Z) por Conglomerado (N = 650)",
    x = NULL,
    y = "Puntaje Estandarizado (Desviaciones Estándar)",
    color = "Conglomerado",
    shape = "Conglomerado"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  ) +
  guides(color = guide_legend(nrow = 2), shape = guide_legend(nrow = 2))

ggsave("../Figures/GraficaPerfilesEstudiantesConglomerados.png", grafica_clusters_estudiantes, width = 8, height = 5, 
       dpi = 300)


#Figura 3. Perfiles Desempeño Estudiantil por Grado

# 1. Calcular media y error estándar por grado y dimensión
datos_grado <- as.data.frame(df_global_std) %>%
  mutate(Grado = factor(df$grado_factor, labels = c("Grado 8° (N = 278)", "Grado 9° (N = 372)"))) %>%
  pivot_longer(cols = all_of(orden_vars), names_to = "Dimension", values_to = "Puntaje_Z") %>%
  group_by(Grado, Dimension) %>%
  summarise(
    Media = mean(Puntaje_Z, na.rm = TRUE),
    EE = sd(Puntaje_Z, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(Dimension = factor(Dimension, levels = orden_vars, labels = nombres_dimensiones))

# 2. Graficar
grafica_perfiles_grado <- ggplot(datos_grado, aes(x = Dimension, y = Media, group = Grado, color = Grado)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = Media - 1.96 * EE, ymax = Media + 1.96 * EE), width = 0.12, linewidth = 0.8) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_color_manual(values = c("#7570b3", "#1b9e77")) +
  labs(
    title = "Comparación de Perfiles de Desempeño por Grado Escolar",
    subtitle = "Media Estandarizada e Intervalo de Confianza del 95%",
    x = NULL,
    y = "Puntaje Estandarizado (Z)",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("../Figures/GraficaPerfilesGrado.png", grafica_perfiles_grado, width = 8, height = 5, 
       dpi = 300)


#Figuras 4: Perfiles Desempeño por Institución

# 1. Calcular media y error estándar por grado y dimensión
datos_institucion <- as.data.frame(df_global_std) %>%
  mutate(Institucion = factor(df$institucion_factor, labels = c("IA (N = 134)", 
                                                                "IB (N = 93)", 
                                                                "IGI (N = 98)", 
                                                                "IGU (N = 58)",
                                                                "IR (N = 123)",
                                                                "IS (N = 125)",
                                                                "IT (N = 19)"))) %>%
  pivot_longer(cols = all_of(orden_vars), names_to = "Dimension", values_to = "Puntaje_Z") %>%
  group_by(Institucion, Dimension) %>%
  summarise(
    Media = mean(Puntaje_Z, na.rm = TRUE),
    EE = sd(Puntaje_Z, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(Dimension = factor(Dimension, levels = orden_vars, labels = nombres_dimensiones))

# 2. Graficar
grafica_perfiles_institucion <- ggplot(
  datos_institucion, aes(x = Dimension, y = Media, group = Institucion, color = Institucion)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_color_manual(values = c("#66a61e", "#d95f02", "#a6761d",
                                "#7570b3", "#e6ab02", "#1b9e77",
                                "#e7298a"
  )) +
  labs(
    title = "Comparación de Perfiles de Desempeño por Institución",
    subtitle = "Media Estandarizada e Intervalo de Confianza del 95%",
    x = NULL,
    y = "Puntaje Estandarizado (Z)",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("../Figures/GraficaPerfilesInstitucion.png", grafica_perfiles_institucion, width = 8, height = 5, 
       dpi = 300)


#Figura Porcentajes

# 1. Calcular porcentajes por institución
datos_colegios <- df %>%
  count(institucion_factor, perfiles_4) %>%
  group_by(institucion_factor) %>%
  mutate(
    Porcentaje = n / sum(n) * 100,
    Perfil = factor(perfiles_4, labels = c(
      "Perfil 1: Alto General",
      "Perfil 2: Alto General / Medio PC y Arg B",
      "Perfil 3: Medio General / Alto PC y Arg B",
      "Perfil 4: Bajo General / Medio Arg A"
    ))
  )

# 2. Graficar
grafica_porcentajes_cluster_institucion <- ggplot(
  datos_colegios, aes(x = institucion_factor, y = Porcentaje, fill = Perfil)) +
  geom_col(width = 0.7, color = "white") +
  geom_text(
    aes(label = ifelse(Porcentaje >= 8, paste0(round(Porcentaje, 0), "%"), "")),
    position = position_stack(vjust = 0.5),
    color = "white",
    fontface = "bold",
    size = 3.5
  ) +
  scale_fill_manual(values = c("#1b9e77", "#377eb8", "#e6ab02", "#d95f02")) +
  labs(
    title = "Distribución Porcentual de Conglomerados Estudiantiles por Institución",
    subtitle = "Porcentaje de Estudiantes en cada Conglomerado dentro de cada Colegio",
    x = "Institución Educativa",
    y = "Porcentaje de Estudiantes (%)",
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 2))

ggsave("../Figures/GraficaPorcentajesClusterInstitucion.png", grafica_porcentajes_cluster_institucion, width = 8, height = 5, 
       dpi = 300)


#Tabla 11

# Variables

vars_hetero <- c(
  "indice_pc",
  "indice_cn",
  "indice_ep",
  "indice_arg_a_escala",
  "indice_arg_b_escala",
  "indice_ld_escala"
)

nombres_hetero <- c(
  "Pensamiento Crítico",
  "Construcción de una Narrativa",
  "Elaboración de Propuestas",
  "Argumentación A*",
  "Argumentación B*",
  "Lectura de Datos*"
)

#Cálculo percentiles y N

tabla_hetero <- data.frame(
  Dimensión = nombres_hetero,
  
  P10 = sapply(
    df[, vars_hetero],
    function(x) quantile(x, 0.10, na.rm = TRUE)
  ),
  
  P25 = sapply(
    df[, vars_hetero],
    function(x) quantile(x, 0.25, na.rm = TRUE)
  ),
  
  Mediana = sapply(
    df[, vars_hetero],
    function(x) quantile(x, 0.50, na.rm = TRUE)
  ),
  
  P75 = sapply(
    df[, vars_hetero],
    function(x) quantile(x, 0.75, na.rm = TRUE)
  ),
  
  P90 = sapply(
    df[, vars_hetero],
    function(x) quantile(x, 0.90, na.rm = TRUE)
  )
)


# Redondear percentiles
tabla_hetero <- tabla_hetero %>%
  mutate(
    across(
      P10:P90,
      ~ round(.x, 2)
    )
  )

#Creamos y exportamos tabla.

anchos_11 = c(2.3, 0.8, 0.8, 1, 0.8, 0.8)

tabla_11 <- formatear_tabla(datos = tabla_hetero,
                            anchos = anchos_11,
                            tamaño = 10)

nota_11 <- paste("*Habilidades expresadas en una escala de 0-3 (escala original 0-4")


exportar_tabla_word(
  tabla = tabla_11,
  nota = nota_11,
  tamaño = 10,
  archivo = "../Figures/Tabla_11.docx"
)