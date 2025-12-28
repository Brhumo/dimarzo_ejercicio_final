#Descargo librerias necesarias y configuro directorio de trabajo
required_packages <- c("tidytext", "tidyverse", "dplyr", "tm", "wordcloud", "RColorBrewer", "dplyr", "textclean", "ggplot2", "ggiraph")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

install.packages("ggiraph")
library("tidytext", "tidyverse", "ggiraph")
library(dplyr)

pathwd <- setwd("~/Escritorio/Ejercicios R/dimarzo_ejercicio_final/corpus2")

pathwd <- getwd()


# Llamo librerias necesarias
library(tidytext) 
library(tidyverse)
library(dplyr)
library(ggplot2)

# Armado de lista con los arhivos .txt en la carpeta corpus2
archivos <- list.files(pattern = "\\.txt$", full.names = TRUE)

# Se realiza limpieza de nombres
textos_archivo <- gsub(".txt", "", archivos, perl = TRUE)

textos_archivo

# Configuro tibble
mensajes <- tibble(textos_archivo = character(),
                   parrafo = numeric(),
                   texto = character()) 

# Iteracion
for (i in 1:length(archivos)){
  textos_iteracion <- read_lines(paste( pathwd, 
                                        archivos[i],
                                        sep = "/"))
  temporal <- tibble(textos_archivo = textos_archivo[i],
                     parrafo = seq_along(textos_iteracion),
                     texto = textos_iteracion)
  mensajes <- bind_rows(mensajes, temporal)
} 

#Tokenizacion
textos_palabras <- mensajes %>% 
  unnest_tokens(palabra, texto)

#Se realiza grafica de nube de palabras con wordcloud
library(wordcloud)

textos_palabras %>% 
  count(palabra, sort = T) %>%
  with(wordcloud(palabra,
                 n,
                 max.words = 450,
                 color = brewer.pal(8, "Paired")))

#Se mejora grafica con wordcloud 2
install.packages("wordcloud2")
library(wordcloud2)

textos_palabras %>%
  count(palabra, sort = T) %>%
  slice_max(n, n = 300) %>% # Use esta funcion porque de lo contrario, con maxWords, me devolvia un error
  wordcloud2(data = ., size = 0.85, 
             shape = 'circle', 
             color = 'random-dark', 
             ellipticity = 0.6, 
             backgroundColor = "white", 
             minRotation = 0,
             maxRotation = 0)

#Limpieza de stopwords
install.packages("stopwords")
library(stopwords)

stopwords1 <- get_stopwords("es")

textos_limpio <- textos_palabras %>% 
  anti_join(stopwords1, by = c("palabra" = "word"))

# Agrego algunas palabras vacias a la limpieza

palabras_vacias <- c ("é", "dos", "si", "tan")

textos_limpio <- textos_limpio %>%
  filter(!palabra %in% palabras_vacias)

#Se genera nube de palabras prescindiendo de las stopwords a partir de reemplazar textos_palabras por textos_limpio en el codigo anterior
textos_limpio %>%
  count(palabra, sort = T) %>%
  slice_max(n, n = 300) %>% # Use esta funcion porque de lo contrario, con maxWords, me devolvia un error
  wordcloud2(data = ., size = 0.55, # Disminui el tamano para mejorar la visualizacion
             shape = 'circle', 
             color = 'random-dark', 
             ellipticity = 0.6, 
             backgroundColor = "white", 
             minRotation = 0,
             maxRotation = 0)

# Visualizacion 1: 10 palabras mas frecuentes por documento
# a) Se agrega data frame con las 10 palabras mas frecuentes por texto
palabras_frecuentes_xtxt <- textos_limpio %>% 
  count(textos_archivo, palabra, sort = TRUE)%>%
  group_by(textos_archivo)%>%
  slice_max(n, n = 10) %>%
  ungroup()

# b) Visualizacion en grafico facetado
palabras_frecuentes_xtxt %>%
  mutate(palabra_ordenada = reorder_within(palabra, n, textos_archivo)) %>%
  ggplot(aes(x=n, y= palabra_ordenada, fill = textos_archivo)) +
  geom_col(show.legend = FALSE) + 
  facet_wrap(~ textos_archivo, scales = "free_y")+
  scale_y_reordered()+
  labs(title = "10 palabras mas frecuentes por documento",
       x = "Frecuencia",
       y = NULL) +
  theme_minimal()

# Visualizacion 2: 5 palabras mas frecuentes en el corpus
# Se filtran las 5 palabras mas frecuentes del corpus
palabras_mas_frecuentes <- textos_limpio %>%
  count(palabra, sort = TRUE) %>%
  slice_max(n ,n = 5) %>%
  pull (palabra)

#Visualizacion comparativa de las cinco palabras mas frecuentes del corpus, segun documento, en grafico de tendencias 
textos_limpio %>%
  filter(palabra %in% palabras_mas_frecuentes) %>%
  count(textos_archivo, palabra) %>%
  ggplot(aes(x = textos_archivo, y = n, group = palabra, color = palabra)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +      
  labs(title = "Evolución de palabras mas frecuentes a través de los documentos",
       x = "Documentos",
       y = "Frecuencia",
       color = "Palabra") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

