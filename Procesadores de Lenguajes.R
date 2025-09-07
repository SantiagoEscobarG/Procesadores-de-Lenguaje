# Paquetes necesarios
library(gutenbergr)
library(tm)
library(tidytext)
library(dplyr)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)


# 1. Obtener el corpus de los libros seleccionados

# Selección de libros de Project Gutenberg
# - Sentimiento trágico de la vida, Unamuno, Miguel  (59852)
# - Que nada se sabe, Sánchez, Francisco (65937)
# - El arte de amar, Ovid (67961)
# - La Divina Comedia, Dante Alighieri (57303)
libros <- gutenberg_download(c(59852, 65937, 67961, 57303),meta_fields = "author")
#libros <- gutenberg_download(c(4908,30155),meta_fields = "author")

Miguel_book <- libros[libros$gutenberg_id=="59852","text"]
Francisco_book <- libros[libros$gutenberg_id=="65937","text"]
Ovid_book <- libros[libros$gutenberg_id=="67961","text"]
Dante_book <- libros[libros$gutenberg_id=="57303","text"]

#Para identificar los términos más usados en el libro debemos 
#crear un Corpus del paquete tm con los siguientes comandos:

require(tm)
corpus_Miguel <- Corpus(VectorSource(Miguel_book))
corpus_Francisco <- Corpus(VectorSource(Francisco_book))
corpus_Ovid <- Corpus(VectorSource(Ovid_book))
corpus_Dante <- Corpus(VectorSource(Dante_book))

books <- gutenberg_download(
  c(59852, 65937, 67961, 57303),
  meta_fields = "author"
)

head(books)



# 2. Términos más frecuentes y nubes de palabras

words <- books %>%
  unnest_tokens(word, text) %>%
  filter(!word %in% stopwords("spanish")) %>%
  count(author, word, sort = TRUE)

top_freq <- words %>%
  group_by(author) %>%
  top_n(15, n) %>%
  arrange(author, desc(n))

print(top_freq)

top_freq %>%
  ggplot(aes(x = reorder(word, n), y = n, fill = author)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~author, scales = "free", ncol = 2) +
  coord_flip() +
  labs(title = "15 términos más frecuentes por libro",
       x = "Palabras", y = "Frecuencia")

library(ggwordcloud)
library(patchwork)

# Visualización combinada: Barra + Nube (Top 15 por autor)
authors <- unique(words$author)

for (a in authors) {
  cat("\nGenerando visualización combinada para:", a, "\n")
  
  # Top 15 términos por autor (usa slice_max en lugar de top_n)
  top_words <- words %>%
    filter(author == a) %>%
    slice_max(n, n = 15, with_ties = FALSE) %>%
    arrange(desc(n))
  
  # Barra
  bar_plot <- ggplot(top_words, aes(x = reorder(word, n), y = n)) +
    geom_col() +
    coord_flip() +
    labs(title = paste("15 términos más frecuentes en", a),
         x = "Palabras", y = "Frecuencia") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  
  # Nube como ggplot (ggwordcloud)
  set.seed(123)  # para que la nube sea reproducible
  cloud_plot <- ggplot(top_words, aes(label = word, size = n)) +
    geom_text_wordcloud_area(rm_outside = TRUE) +
    scale_size_area(max_size = 20) +
    labs(title = "Nube de palabras (Top 15)") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"),
          axis.text = element_blank(),
          axis.title = element_blank(),
          panel.grid = element_blank())
  
  # Lado a lado
  print(bar_plot | cloud_plot)
}



# 3. Calcular índice TF-IDF

library(tidytext)
library(dplyr)
words <- libros %>%
  unnest_tokens(word,text) %>%
  count(author,word,sort=TRUE)

# Cálculo del índice TF-IDF con R
rated_words <- words %>%
  bind_tf_idf(word,author,n) %>%
  arrange(desc(tf_idf))

top_tfidf <- rated_words %>%
  group_by(author) %>%
  top_n(15, tf_idf) %>%
  arrange(author, desc(tf_idf))



# 4. Representar gráficamente los 15 términos más característicos

top_tfidf %>%
  ggplot(aes(x = reorder(word, tf_idf), y = tf_idf, fill = author)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~author, scales = "free", ncol = 2) +
  coord_flip() +
  labs(title = "15 términos más característicos (TF-IDF) por libro",
       x = "Palabras", y = "TF-IDF")



# 5. Comparación: términos frecuentes vs característicos


# 6. Nuevo análisis con TF-IDF para dos libros


# Descargar los dos libros (ejemplo: La Ilíada y La Odisea)
homer_books <- gutenberg_download(c(76, 7195),
                                  meta_fields = "title")

# Tokenización en palabras + conteo por título
homer_words <- homer_books %>%
  unnest_tokens(word, text) %>%
  filter(!word %in% stopwords("spanish")) %>% 
  count(title, word, sort = TRUE)

# Calcular TF-IDF
homer_tfidf <- homer_words %>%
  bind_tf_idf(word, title, n) %>%
  arrange(desc(tf_idf))

# Seleccionar las 15 palabras más representativas por obra
top_homer <- homer_tfidf %>%
  group_by(title) %>%
  top_n(15, tf_idf) %>%
  ungroup() %>%
  arrange(title, desc(tf_idf))

# Visualización
top_homer %>%
  mutate(word = reorder_within(word, tf_idf, title)) %>%
  ggplot(aes(word, tf_idf, fill = title)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~title, ncol = 2, scales = "free") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "15 términos más representativos (TF-IDF)",
       x = "Palabras", y = "TF-IDF")
