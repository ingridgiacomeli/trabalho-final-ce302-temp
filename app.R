library(shiny)
library(tidyverse)
library(lubridate)
library(plotly)
library(DT)
library(readr)
library(wordcloud2)
library(purrr)
library(stringr)

# Cores 
COR_PRIMARIA <- "#F4A460" 
COR_SECUNDARIA <- "#CD853F" 
COR_CINZA_CLARO <- "#B0C4DE" 


# CSS 
estilo_allrecipes <- tags$style(HTML(paste0("
/* Cor de fundo do cabeçalho do tabset */
 .nav-tabs {
background-color: white; 
 border-bottom: 3px solid ", COR_SECUNDARIA, "; /* Borda inferior mais escura */
}

 /* Abas Inativas */
 .nav-tabs > li > a {
 color: #666; /* Texto cinza escuro */
 border: none;
 border-radius: 0;
 font-weight: bold;
 font-size: 16px;
 padding: 10px 15px;
 }

 /* Abas Ativas */
 .nav-tabs > li.active > a, 
 .nav-tabs > li.active > a:hover, 
 .nav-tabs > li.active > a:focus {
 color: ", COR_SECUNDARIA, "; /* Cor do texto da aba ativa (Cobre) */
 background-color: #fff;
 border: none;
 border-bottom: 3px solid ", COR_PRIMARIA, "; /* Linha Laranja/Areia por baixo */
 }
 
 /* Hover nas abas */
 .nav-tabs > li > a:hover {
 color: ", COR_PRIMARIA, "; /* Texto laranjado no hover */
 background-color: #f7f7f7;
 border: none;
 }
 
 /* Título principal do Dashboard */
 .title {
 color: ", COR_SECUNDARIA, ";
 font-weight: 900;
 }
 
 /* Títulos dos Painéis (h3/h4) */
 h3, h4 {
 color: ", COR_SECUNDARIA, ";
 font-weight: bold;
 }
 
 /* Estilo dos gráficos (para usar a cor primária) */
 .recharts-bar-chart .recharts-surface path { fill: ", COR_PRIMARIA, " !important; }
")))


#DADOS
all_recipes <- readr::read_csv(
  'https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-16/all_recipes.csv',
  show_col_types = FALSE
)

cuisines <- readr::read_csv(
  'https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-16/cuisines.csv',
  show_col_types = FALSE
)

cleaned_ingredients <- readr::read_csv(
  'https://raw.githubusercontent.com/ingridgiacomeli/trabalho_ce302/refs/heads/main/clean_ingredients.csv',
  show_col_types = FALSE
)

# Pré-processamento
all_recipes <- all_recipes %>%
  mutate(date_published = as_datetime(date_published),
         year = year(date_published))

anos_disponiveis <- sort(unique(na.omit(all_recipes$year)))
if(length(anos_disponiveis) == 0) anos_disponiveis <- year(Sys.Date())

# Bloco 6
dados_nutricional <- inner_join(all_recipes, cuisines %>% select(name, country), by = "name") %>%
  filter(!is.na(country))

# Bloco 3 e 4
ingredient_tokens <- cleaned_ingredients$ingredient

# Bloco 4 e 5
dados_tempo_nota <- cuisines %>%
  mutate(
    avg_rating = as.numeric(avg_rating),
    total_time = as.numeric(total_time),
    prep_time = as.numeric(prep_time),
    cook_time = as.numeric(cook_time),
    tempo_cat = case_when(
      total_time <= 30 ~ "<30 min",
      total_time <= 60 ~ "30-60 min",
      total_time <= 120 ~ "1-2 h",
      TRUE ~ ">2 h"
    ),
    nota_cat = case_when(
      avg_rating < 2 ~ "<2",
      avg_rating < 3 ~ "2-3",
      avg_rating < 4 ~ "3-4",
      avg_rating < 5 ~ "4-5",
      TRUE ~ "5"
    )
  )

#Funções para unificar as abas do grupo 


get_ingredient_matches <- function(recipe_str, token_list) {
  recipe_str <- tolower(recipe_str)
  # str_detect e fixed são mais rápidos para correspondência de strings literais
  token_list[str_detect(recipe_str, fixed(token_list))]
}


get_ingredient_arr <- function(tokens, recipe_str) {
  tokens[sapply(tokens, grepl, tolower(recipe_str))]
}

#UI
ui <- fluidPage(
  
  estilo_allrecipes, 
  
  titlePanel("Dashboard AllRecipes"),
  #ABA 1
  tabsetPanel(
    
    tabPanel("1. Tendência & Ranking",
             fluidRow(
               column(4, wellPanel(h4("Total de Receitas no Período"), h2(textOutput("total_geral_1")))),
               column(4, wellPanel(h4("Total de Receitas com Países / Tipo de Cozinha"), h2(textOutput("total_com_pais_1")))),
               column(4, wellPanel(h4("Selecione o intervalo de anos"),
                                   sliderInput("anos_sel_1", label = NULL, min = min(anos_disponiveis), max = max(anos_disponiveis),
                                               value = c(min(anos_disponiveis), max(anos_disponiveis)), sep = "")))
             ),
             hr(),
             fluidRow(
               
               column(6, h3(textOutput("titulo_grafico_1")), plotlyOutput("plot_tendencia_1", height = "450px")),
               column(6, h3("Ranking de Cozinhas"), DTOutput("tab_paises_1", height = "450px"))
             )
    ),
    
    #ABA2
    tabPanel("2. Ingredientes mais Comuns",
             fluidRow(
               column(3, wellPanel(
                 h4("Filtros"),
                 sliderInput("anos_sel_2", "Selecione intervalo de anos:", min = min(anos_disponiveis), max = max(anos_disponiveis),
                             value = c(min(anos_disponiveis), max(anos_disponiveis)), step = 1, sep = ""),
                 uiOutput("country_selector_2"),
                 numericInput("top_n_2", "Top N ingredientes na nuvem:", value = 50, min = 10, max = 300, step = 10),
                 actionButton("refresh_wc_2", "Atualizar Nuvem")
               )),
               column(6, h3("Nuvem de Palavras dos Ingredientes"), wordcloud2Output("wc_plot_2", height = "600px")),
               column(3, h3("Tabela de Frequência"), DTOutput("tbl_ingredientes_2", height = "100px"))
             )
    ),
    
    #ABA 3
    tabPanel("3. Análise Ingredientes / Nota",
             fluidRow(column(12, h3("Ingredientes vs. Nota"), plotOutput("graf_ingredientes_nota_3", height = "200px"))),
             br(),
             fluidRow(
               column(3,
                      checkboxGroupInput("nota_sel_3", "Selecione intervalo de notas:",
                                         choices = c("0-1"=0, "1-2"=1, "2-3"=2, "3-4"=3, "4-5"=4), selected = c(0,1,2,3,4)),
                      selectInput("pais_sel_3", "Tipo de cozinha (opcional):",
                                  choices = c("(todos)", sort(unique(cuisines$country))), selected = "(todos)"),
                      numericInput("topN_3", "Top N ingredientes/países:", value = 20, min = 5)),
               column(5, h3("Frequência de Ingredientes"), plotlyOutput("bar_freq_3", height = "500px")),
               column(4, h3("Ranking de Países por Ingrediente"), DTOutput("tab_freq_3", height = "400px"))
             )
    ),
    
    #ABA 4
    tabPanel("4. Análise Tempo / Nota",
             fluidRow(column(12, h3("Tempo Total de Preparo vs. Nota"), plotOutput("graf_tempo_nota_4", height = "200px"))),
             br(),
             fluidRow(
               column(3,
                      checkboxGroupInput("tempo_filtrar_4", "Selecione intervalo(s) de tempo:",
                                         choices = unique(dados_tempo_nota$tempo_cat), selected = unique(dados_tempo_nota$tempo_cat)),
                      checkboxGroupInput("nota_filtrar_4", "Selecione intervalo(s) de nota:",
                                         choices = unique(dados_tempo_nota$nota_cat), selected = unique(dados_tempo_nota$nota_cat)),
                      sliderInput("top_n_4", "Número máximo de cozinhas exibidas:", min = 1, max = 30, value = 10)),
               column(5, h3("Frequência de Receitas por Cozinha"), plotOutput("grafico_frequencia_4", height = "400px")),
               column(4, h3("Detalhes de Tempo por Cozinha"), DTOutput("tabela_4"))
             )
    ),
    
    #ABA 5
    tabPanel("5. Exploração Nota/Avaliações",
             fluidRow(
               column(6, sliderInput("rating_filter_5", "Filtrar por Nota Média:", min = 0, max = 5, value = c(3, 5), step = 0.1)),
               column(6, sliderInput("ratings_count_5", "Filtrar por Total de Avaliações:", min = 0,
                                     max = max(all_recipes$total_ratings, na.rm = TRUE), value = c(0, max(all_recipes$total_ratings, na.rm = TRUE))))
             ),
             br(),
             fluidRow(
               column(6, h3("Nota Média vs Total de Avaliações"), plotOutput("scatterPlot_5", height = "400px")),
               column(6, h3("Receitas Filtradas"), DTOutput("table_5"))
             )
    ),
    
    # ABA 6
    tabPanel("6. Ranking Nutricional",
             fluidRow(
               column(6, sliderInput("topN_6", "Número de cozinhas a exibir:", min = 1, max = 30, value = 30, step = 1)),
               column(6, selectInput("nutriente_6", "Macronutrientes - Ordenar por:",
                                     choices = c("Calorias" = "cal_media", "Proteínas" = "prot_media",
                                                 "Carboidratos" = "carb_media", "Gordura" = "fat_media"),
                                     selected = "cal_media"))
             ),
             br(),
             fluidRow(
               column(6, h3("Ranking Gráfico"), plotOutput("grafico_6", height = "500px")),
               column(6, h3("Tabela Detalhada"), DTOutput("tabela_6", height = "400px"))
             )
    )
  )
)

#SERVER
server <- function(input, output, session) {
  
  #ABA 1
  receitas_filtradas_1 <- reactive({
    all_recipes %>%
      filter(year(date_published) >= input$anos_sel_1[1] &
               year(date_published) <= input$anos_sel_1[2])
  })
  nomes_periodo_1 <- reactive({ receitas_filtradas_1() %>% pull(name) })
  cuisines_filtrado_1 <- reactive({ cuisines %>% filter(name %in% nomes_periodo_1()) })
  
  output$total_geral_1 <- renderText({ nrow(receitas_filtradas_1()) })
  output$total_com_pais_1 <- renderText({ nrow(cuisines_filtrado_1()) })
  output$titulo_grafico_1 <- renderText({ paste0("Tendência: Crescimento de Receitas (", input$anos_sel_1[1], " a ", input$anos_sel_1[2], ")") })
  
  output$plot_tendencia_1 <- renderPlotly({
    df <- receitas_filtradas_1() %>% mutate(year = year(date_published)) %>% count(year)
    p <- ggplot(df, aes(x = factor(year), y = n, group = 1)) +
      geom_line(color = COR_PRIMARIA, linewidth = 1.2) + geom_point(color = COR_SECUNDARIA, size = 3) +
      labs(x = "Ano", y = "Número de receitas") + theme_minimal(base_size = 14) +
      theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
    ggplotly(p) %>% layout(margin = list(t = 50, b = 50))
  })
  
  output$tab_paises_1 <- renderDT({
    df <- cuisines_filtrado_1() %>% count(country, name = "qtd_receitas") %>% arrange(desc(qtd_receitas)) %>%
      mutate(proporcao = round(qtd_receitas / sum(qtd_receitas) * 100, 2))
    
    # Tradução das Colunas
    df %>%
      rename(`Cozinha` = country, `Quantidade de Receitas` = qtd_receitas, `Proporção (%)` = proporcao) %>%
      datatable(rownames = FALSE, options = list(pageLength = 10, searching = FALSE, dom = 'tip'))
  })
  
  #ABA 2
  receitas_filtradas_2 <- reactive({
    intervalo <- input$anos_sel_2
    all_recipes %>% filter(!is.na(year) & year >= intervalo[1] & year <= intervalo[2])
  })
  nomes_periodo_2 <- reactive({ receitas_filtradas_2() %>% pull(name) %>% unique() })
  cuisines_filtrado_2 <- reactive({
    nm <- nomes_periodo_2()
    if(length(nm) == 0) return(cuisines[0, ])
    cuisines %>% filter(name %in% nm)
  })
  
  top_cozinhas_2 <- reactive({
    df <- cuisines_filtrado_2() %>% count(country, name = "quantidade") %>% arrange(desc(quantidade))
    head(df$country, 10)
  })
  
  output$country_selector_2 <- renderUI({
    checkboxGroupInput("country_sel_top_2", "Selecione cozinhas:", choices = top_cozinhas_2(), selected = top_cozinhas_2())
  })
  
  ingredient_filtered_2 <- reactive({
    cui <- cuisines_filtrado_2()
    sel_countries <- input$country_sel_top_2
    if(nrow(cui) == 0 || length(sel_countries) == 0) return(tibble(ingredient = character(0), n = integer(0)))
    cui <- cui %>% filter(country %in% sel_countries)
    
    tok_list <- map(cui$ingredients, ~ get_ingredient_matches(.x, cleaned_ingredients$ingredient))
    cui_tokens <- tibble(country = rep(cui$country, times = sapply(tok_list, length)),
                         ingredient = unlist(tok_list)) %>% filter(ingredient != "")
    
    cui_tokens %>% group_by(ingredient) %>% summarise(n = n(), .groups = "drop") %>% arrange(desc(n))
  })
  
  ingredient_cache_2 <- reactiveVal(NULL)
  observeEvent(input$refresh_wc_2, { ingredient_cache_2(ingredient_filtered_2()) })
  
  output$wc_plot_2 <- renderWordcloud2({
    df <- ingredient_cache_2()
    if(is.null(df) || nrow(df) == 0) return(NULL)
    df %>% slice_max(n, n = input$top_n_2) %>% 
      wordcloud2(size = 1, 
                 color = rep(c(COR_PRIMARIA, COR_SECUNDARIA, COR_CINZA_CLARO), length.out = input$top_n_2)) 
  })
  
  output$tbl_ingredientes_2 <- renderDT({
    df <- ingredient_filtered_2()
    # Tradução das Colunas
    df %>% arrange(desc(n)) %>% 
      rename(`Ingrediente` = ingredient, `Frequência` = n) %>%
      datatable(options = list(pageLength = 10))
  })
  
  #ABA 3
  output$graf_ingredientes_nota_3 <- renderPlot({
    df <- cuisines %>%
      filter(!is.na(avg_rating), !is.na(ingredients)) %>%
      mutate(qtd_ingredientes = str_count(ingredients, ",") + 1, avg_rating = as.numeric(avg_rating))
    correlacao <- cor(df$qtd_ingredientes, df$avg_rating, use = "complete.obs")
    
    ggplot(df, aes(x = qtd_ingredientes, y = avg_rating)) +
      geom_jitter(alpha = 0.2, color = COR_CINZA_CLARO) + 
      geom_smooth(method = "lm", color = COR_SECUNDARIA) +
      labs(title = paste("Correlação de Pearson:", round(correlacao, 3)),
           x = "Quantidade de Ingredientes", y = "Nota Média") + theme_minimal()
  })
  
  receitas_filtradas_3 <- reactive({
    df <- cuisines %>% filter(!is.na(avg_rating), !is.na(ingredients))
    
    if (!is.null(input$nota_sel_3)) {
      faixa_min <- as.numeric(input$nota_sel_3)
      faixa_max <- faixa_min + 1
      df <- df %>% filter(avg_rating >= min(faixa_min), avg_rating <= max(faixa_max))
    }
    
    if (input$pais_sel_3 != "(todos)") {
      df <- df %>% filter(country == input$pais_sel_3)
    }
    df
  })
  
 
  receitas_tokens_3 <- reactive({
    df <- receitas_filtradas_3()
    if(nrow(df) == 0) return(tibble(name=character(), avg_rating=numeric(), tokens=character()))
    
    df %>%
      rowwise() %>%
      mutate(tokens = list(get_ingredient_matches(ingredients, ingredient_tokens))) %>% 
      ungroup() %>% select(name, avg_rating, tokens) %>% tidyr::unnest(tokens)
  })
  
  output$bar_freq_3 <- renderPlotly({
    df <- receitas_tokens_3() %>% count(tokens, sort = TRUE) %>% slice_head(n = input$topN_3)
    p <- ggplot(df, aes(x = reorder(tokens, n), y = n)) +
      geom_col(fill = COR_PRIMARIA) + coord_flip() +
      labs(x = "Ingrediente", y = "Frequência", title = paste("Top", input$topN_3, "ingredientes para as notas selecionadas")) +
      theme_minimal() + theme(plot.title = element_text(face = "bold", size = 14))
    ggplotly(p)
  })
  
  ranking_paises_3 <- reactive({
    df <- receitas_filtradas_3()
    if(nrow(df) == 0) return(tibble(Country = character(0), Total_Ingredientes = integer(0)))
    
    df_tokens <- df %>%
      rowwise() %>%
      mutate(tokens = list(get_ingredient_matches(ingredients, ingredient_tokens))) %>% 
      ungroup() %>% select(country, tokens) %>% tidyr::unnest(tokens) %>% filter(tokens != "")
    
    df_tokens %>% group_by(country) %>% summarise(Total_Ingredientes = n(), .groups = "drop") %>%
      arrange(desc(Total_Ingredientes)) %>% slice_head(n = input$topN_3)
  })
  
  output$tab_freq_3 <- renderDT({ 
    # Tradução das Colunas
    ranking_paises_3() %>% 
      rename(`País / Cozinha` = country, `Total de Ingredientes` = Total_Ingredientes) %>%
      datatable(options = list(pageLength = 10)) 
  })
  
  #ABA 4
  
  grafico_tempo_nota_4 <- function(dados, max_time = 480) {
    dados_proc <- dados %>% filter(!is.na(avg_rating), !is.na(total_time), total_time > 0, total_time <= max_time)
    correlacao <- cor(dados_proc$total_time, dados_proc$avg_rating, use = "complete.obs")
    ggplot(dados_proc, aes(x = total_time, y = avg_rating)) +
      geom_jitter(alpha = 0.2, color = COR_CINZA_CLARO) + 
      geom_smooth(method = "lm", color = COR_SECUNDARIA) +
      labs(title = paste("Correlação de Pearson:", round(correlacao,3)),
           x = "Tempo Total de Preparo (minutos)", y = "Nota (0-5)") + theme_minimal()
  }
  
  output$graf_tempo_nota_4 <- renderPlot({ grafico_tempo_nota_4(dados_tempo_nota) })
  
  dados_filtrados_4 <- reactive({
    dados_tempo_nota %>%
      filter(tempo_cat %in% input$tempo_filtrar_4, nota_cat %in% input$nota_filtrar_4)
  })
  
  output$grafico_frequencia_4 <- renderPlot({
      df <- dados_filtrados_4() %>% 
      count(country) %>% 
      arrange(desc(n)) %>% 
      slice_head(n = input$top_n_4)
    
    if (nrow(df) == 0) {
      return(NULL) 
    }
    
    ggplot(df, aes(x = reorder(country, n), y = n)) +
      geom_col(fill = COR_PRIMARIA) + 
      coord_flip() +
      labs(x = "Cozinha", y = "Número de receitas", title = paste("Top", input$top_n_4, "cozinhas")) +
      theme_minimal() + 
      theme( 
        axis.title = element_text(size = 14), 
        axis.text = element_text(size = 14)
      ) 
  })
  
  output$tabela_4 <- renderDT({
    df_resumo <- dados_filtrados_4() %>%
      group_by(country) %>%
      summarise(
        prep_media = round(mean(prep_time, na.rm = TRUE),1),
        cook_media = round(mean(cook_time, na.rm = TRUE),1), 
        n_receitas = n()) %>%
      arrange(desc(n_receitas)) %>% slice_head(n = input$top_n_4)
    
    # Tradução das Colunas
    df_resumo %>%
      rename(`Cozinha` = country, `Preparo Médio (min)` = prep_media, 
             `Cozimento Médio (min)` = cook_media, `Total de Receitas` = n_receitas) %>%
      datatable(options = list(pageLength = 5, lengthChange = FALSE))
  })
  
  #ABA 5
  filtered_data_5 <- reactive({
    all_recipes %>%
      filter(avg_rating >= input$rating_filter_5[1],
             avg_rating <= input$rating_filter_5[2],
             total_ratings >= input$ratings_count_5[1],
             total_ratings <= input$ratings_count_5[2])
  })
  
  output$scatterPlot_5 <- renderPlot({
    ggplot(filtered_data_5(), aes(x = total_ratings, y = avg_rating)) +
      geom_point(alpha = 0.6, color = COR_PRIMARIA) +
      labs(title = "Dispersão da Nota Média vs Total de Avaliações", 
           x = "Total de Avaliações", y = "Nota Média") +
      theme_minimal()
  })
  
  output$table_5 <- renderDT({
    df_tabela <- filtered_data_5() %>%
      select(name, avg_rating, total_ratings, url) %>%
      arrange(desc(total_ratings))
    
    # Tradução das Colunas
    df_tabela %>%
      rename(`Nome da Receita` = name, `Nota Média` = avg_rating, 
             `Total de Avaliações` = total_ratings, `URL` = url) %>%
      datatable(escape = FALSE, options = list(pageLength = 5), rownames = FALSE)
  })
  
  #ABA 6
  ranking_reativo_6 <- reactive({
    ranking <- dados_nutricional %>%
      group_by(country) %>%
      summarise(
        n_receitas = n(), cal_media = mean(calories, na.rm = TRUE), prot_media = mean(protein, na.rm = TRUE),
        carb_media = mean(carbs, na.rm = TRUE), fat_media = mean(fat, na.rm = TRUE),
        nota_media = mean(avg_rating, na.rm = TRUE)
      ) %>%
      slice_max(order_by = n_receitas, n = input$topN_6)
    
    ranking %>% arrange(desc(.data[[input$nutriente_6]]))
  })
  
  output$grafico_6 <- renderPlot({
    df <- ranking_reativo_6()
    nutriente_selecionado <- input$nutriente_6
    nutriente_nome <- names(which(c("cal_media"="Calorias","prot_media"="Proteínas",
                                    "carb_media"="Carboidratos","fat_media"="Gordura")==nutriente_selecionado))
    
    ggplot(df, aes(x = reorder(country, .data[[nutriente_selecionado]]), y = .data[[nutriente_selecionado]],
                   fill = .data[[nutriente_selecionado]])) +
      geom_col() + coord_flip() + 
      scale_fill_gradient(low = COR_CINZA_CLARO, high = COR_PRIMARIA, name = "Valor") +
      labs(title = paste("Top", input$topN_6, "Cozinhas por Média de", nutriente_nome),
           x = "País / Tipo de Cozinha",
           y = paste0("Quantidade Média de ", nutriente_nome, " (g ou Cal)")) +
      theme_minimal() + theme(plot.title = element_text(face = "bold", size = 16))
  })
  
  output$tabela_6 <- renderDT({
    df_tabela <- ranking_reativo_6() %>%
      mutate(across(where(is.numeric), ~ round(.x, 0)))
    
    # Tradução das Colunas
    df_tabela %>%
      rename("Cozinha" = country, "Receitas" = n_receitas, "Calorias (kcal)" = cal_media, 
             "Proteínas (g)" = prot_media, "Carboidratos (g)" = carb_media, 
             "Gordura (g)" = fat_media, "Nota Média" = nota_media) %>%
      datatable(options = list(pageLength = 10))
  })
  
}

#APP
shinyApp(ui, server)