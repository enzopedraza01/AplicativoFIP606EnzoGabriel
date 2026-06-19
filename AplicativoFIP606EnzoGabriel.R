library(shiny)
library(bslib)
library(tidyverse)
library(googlesheets4)
library(DT)
library(car)
library(agricolae)
library(lme4)          
library(lmerTest)      
library(DHARMa)
library(waiter)        
library(ScottKnott)
library(multcomp)
library(MASS)
library(factoextra)
library(writexl)
library(leaflet)
library(drc)
library(metafor)

# Desativa login (requer planilha configurada como "Qualquer pessoa com o link")
gs4_deauth()

# Garantir que o Pandoc é encontrado pelo rmarkdown (útil se rodando fora do RStudio)
if (!rmarkdown::pandoc_available()) {
  caminhos_pandoc <- c(
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
    "C:/Program Files/RStudio/bin/pandoc",
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin",
    "C:/Program Files/RStudio/resources/app/bin/pandoc"
  )
  for (caminho in caminhos_pandoc) {
    if (dir.exists(caminho)) {
      Sys.setenv(RSTUDIO_PANDOC = caminho)
      if (rmarkdown::pandoc_available()) break
    }
  }
}

# Função auxiliar para transformar os dados
aplicar_transformacao <- function(y, metodo) {
  if(metodo == "Log(y+1)") return(log(y + 1))
  if(metodo == "Raiz(y+0.5)") return(sqrt(y + 0.5))
  return(y)
}

# Função auxiliar para aplicar estilo gráfico (COM CONTROLE DE TÍTULO E LEGENDA)
aplicar_estilo_grafico <- function(p, fonte, tam_titulo, tam_eixos, tam_legenda, rotacionar_x, show_title = TRUE, show_legend = TRUE) {
  p <- p + theme(
    text = element_text(family = fonte),
    plot.title = element_text(size = tam_titulo, face = "bold"),
    axis.title = element_text(size = tam_eixos),
    axis.text = element_text(size = tam_eixos - 2),
    legend.title = element_text(size = tam_legenda),
    legend.text = element_text(size = tam_legenda - 2)
  )
  if (rotacionar_x == 45) {
    p <- p + theme(axis.text.x = element_text(angle = 45, hjust = 1))
  } else if (rotacionar_x == 90) {
    p <- p + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
  }
  
  if (!show_title) {
    p <- p + theme(plot.title = element_blank())
  }
  if (!show_legend) {
    p <- p + theme(legend.position = "none")
  }
  
  return(p)
}

# Função auxiliar para calcular CCC de Lin
calcular_ccc <- function(x, y) {
  ok <- complete.cases(x, y)
  x <- x[ok]
  y <- y[ok]
  n <- length(x)
  if(n < 2) return(NULL)
  
  mean_x <- mean(x)
  mean_y <- mean(y)
  var_x <- var(x)
  var_y <- var(y)
  sd_x <- sd(x)
  sd_y <- sd(y)
  
  r <- cor(x, y, method = "pearson")
  
  num <- 2 * r * sd_x * sd_y
  den <- var_x + var_y + (mean_x - mean_y)^2
  ccc <- num / den
  
  c_b <- ccc / r
  
  return(list(
    n = n,
    ccc = ccc,
    r = r,
    c_b = c_b,
    mean_x = mean_x,
    mean_y = mean_y,
    sd_x = sd_x,
    sd_y = sd_y
  ))
}

# Módulo Shiny para Exportação de Gráficos (COM FATOR DE ESCALA)
exportPlotUI <- function(id) {
  ns <- NS(id)
  accordion(
    open = FALSE,
    accordion_panel(
      "Exportação de Gráfico Profissional",
      icon = icon("download"),
      layout_columns(
        selectInput(ns("format"), "Formato:", choices = c("PNG" = "png", "TIFF" = "tiff", "PDF" = "pdf")),
        selectInput(ns("dpi"), "Resolução (DPI):", choices = c("300" = 300, "600" = 600)),
        numericInput(ns("scale"), "Zoom (Escala):", value = 1, min = 0.1, max = 5, step = 0.1),
        numericInput(ns("width"), "Largura (cm):", value = 16, min = 5, max = 50),
        numericInput(ns("height"), "Altura (cm):", value = 12, min = 5, max = 50),
        col_widths = c(4, 4, 4, 6, 6)
      ),
      downloadButton(ns("download"), "Baixar Gráfico", class = "btn-secondary btn-sm w-100")
    )
  )
}

exportPlotServer <- function(id, plot_reactive, filename_prefix = "grafico") {
  moduleServer(id, function(input, output, session) {
    output$download <- downloadHandler(
      filename = function() {
        paste0(filename_prefix, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".", input$format)
      },
      content = function(file) {
        p <- plot_reactive()
        # ggsave utilizando centímetros e aplicando o Fator de Escala (Zoom)
        ggsave(file, plot = p, device = input$format, width = input$width, height = input$height, units = "cm", dpi = as.numeric(input$dpi), scale = input$scale)
      }
    )
  })
}

# Helpers para Exportação de Tabelas
export_table_ui <- function(id_prefix) {
  layout_columns(
    downloadButton(paste0(id_prefix, "_download_csv"), "Exportar CSV", class = "btn-outline-primary btn-sm w-100"),
    downloadButton(paste0(id_prefix, "_download_xlsx"), "Exportar Excel", class = "btn-outline-success btn-sm w-100"),
    col_widths = c(6, 6)
  )
}

export_table_server <- function(id_prefix, input, output, data_reactive, filename_prefix = "tabela") {
  output[[paste0(id_prefix, "_download_csv")]] <- downloadHandler(
    filename = function() { paste0(filename_prefix, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv") },
    content = function(file) {
      df_out <- data_reactive()
      if (is.null(df_out)) return()
      write.csv(df_out, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  output[[paste0(id_prefix, "_download_xlsx")]] <- downloadHandler(
    filename = function() { paste0(filename_prefix, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx") },
    content = function(file) {
      df_out <- data_reactive()
      if (is.null(df_out)) return()
      writexl::write_xlsx(df_out, path = file)
    }
  )
}

# Helper UI para Estilização de Gráficos (COM OCULTAÇÃO DE TÍTULO/LEGENDA)
grafico_estilo_ui <- function(id_prefix) {
  accordion(
    open = FALSE,
    accordion_panel(
      "Personalização Visual do Gráfico",
      icon = icon("sliders"),
      layout_columns(
        checkboxInput(paste0(id_prefix, "_show_title"), "Exibir Título", value = TRUE),
        checkboxInput(paste0(id_prefix, "_show_legend"), "Exibir Legenda", value = TRUE),
        col_widths = c(6, 6)
      ),
      selectInput(paste0(id_prefix, "_font_family"), "Família da Fonte:", choices = c("Arial", "Times New Roman"), selected = "Arial"),
      sliderInput(paste0(id_prefix, "_font_title"), "Tamanho Fonte Título:", min = 10, max = 24, value = 14),
      sliderInput(paste0(id_prefix, "_font_axes"), "Tamanho Fonte Eixos:", min = 8, max = 20, value = 12),
      sliderInput(paste0(id_prefix, "_font_legend"), "Tamanho Fonte Legenda:", min = 8, max = 20, value = 10),
      radioButtons(paste0(id_prefix, "_font_rot_x"), "Rotação Eixo X:", choices = c("0°" = 0, "45°" = 45, "90°" = 90), inline = TRUE)
    )
  )
}

# Configuração da Splash Screen
tela_carregamento <- spin_flower()

ui <- page_navbar(
  title = "Plataforma de Análise de Dados",
  theme = bs_theme(
    version = 5,
    primary = "#0f172a",       
    secondary = "#475569",     
    success = "#0d9488",       
    info = "#0284c7",          
    warning = "#d97706",       
    danger = "#e11d48",        
    bg = "#ffffff",
    fg = "#1e293b",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),
  
  header = tagList(
    use_waiter(),
    waiter_show_on_load(html = tagList(tela_carregamento, h4("Carregando ambiente estatístico...", style = "color:white; margin-top: 20px;")))
  ),
  
  # ==========================================
  # BARRA LATERAL GERAL: IMPORTAÇÃO DE DADOS
  # ==========================================
  sidebar = sidebar(
    title = "1. Importação de Dados",
    p(class = "text-muted", "A planilha deve estar configurada como 'Qualquer pessoa com o link' (Leitor)."),
    
    tooltip(
      textInput("link", "Link do Google Sheets:", placeholder = "Cole o link aqui..."),
      "Cole a URL completa da sua planilha do Google Drive. O acesso não pode ser restrito."
    ),
    
    tooltip(
      actionButton("fetch", "Buscar Abas", class = "btn-info", icon = icon("search")),
      "Clique para ler a estrutura do arquivo e encontrar todas as abas da planilha."
    ),
    hr(),
    uiOutput("sheet_selector"),
    uiOutput("load_btn"),
    hr(),
    uiOutput("import_status")
  ),
  
  # ==========================================
  # ABA: DADOS E EXPLORATÓRIA
  # ==========================================
  nav_panel("Dados e Exploratória",
            layout_sidebar(
              sidebar = sidebar(
                title = "Análise Exploratória",
                tooltip(
                  uiOutput("ui_eda_resp"),
                  "Selecione a variável numérica que contém as observações que você quer resumir (Ex: severidade, produtividade)."
                ),
                tooltip(
                  uiOutput("ui_eda_fator"),
                  "Selecione um fator categórico para calcular estatísticas (Média, DP, Máx, Mín) separadas por cada grupo."
                ),
                hr(),
                h6("Exportar Dados Atuais"),
                export_table_ui("wran_table")
              ),
              navset_card_underline(
                nav_panel("Dados Brutos",
                          DTOutput("tabela_dados")),
                
                nav_panel("Data Wrangling / Edição",
                          card(
                            card_header("Edição Dinâmica do Conjunto de Dados", class = "bg-light"),
                            card_body(
                              layout_columns(
                                card(
                                  card_header("Converter em Fator (as.factor)", class = "bg-transparent text-secondary font-weight-bold"),
                                  selectInput("wran_to_factor", "Selecionar Colunas:", choices = NULL, multiple = TRUE),
                                  actionButton("btn_to_factor", "Converter para Fator", class = "btn-primary w-100")
                                ),
                                card(
                                  card_header("Renomear Níveis", class = "bg-transparent text-secondary font-weight-bold"),
                                  selectInput("wran_factor_col", "Selecionar Fator:", choices = NULL),
                                  uiOutput("wran_levels_ui"),
                                  actionButton("btn_rename_levels", "Aplicar Rótulos", class = "btn-primary w-100")
                                ),
                                card(
                                  card_header("Filtragem & Limpeza", class = "bg-transparent text-secondary font-weight-bold"),
                                  selectInput("wran_filter_col", "Filtrar por Coluna:", choices = NULL),
                                  selectInput("wran_filter_op", "Operador:", choices = c("==", "!=", ">", "<", ">=", "<=", "Contém")),
                                  textInput("wran_filter_val", "Valor do Filtro:"),
                                  actionButton("btn_apply_filter", "Aplicar Filtro", class = "btn-danger w-100 mb-2"),
                                  actionButton("btn_exclude_selected", "Excluir Linhas Selecionadas", class = "btn-warning w-100 mb-2"),
                                  actionButton("btn_reset_data", "Resetar Todos os Dados", class = "btn-outline-secondary w-100")
                                ),
                                col_widths = c(4, 4, 4)
                              )
                            )
                          )),
                
                nav_panel("Estatística Descritiva",
                          DTOutput("tabela_descritiva"),
                          export_table_ui("eda_table"))
              )
            )
  ),
  
  # ==========================================
  # ABA: TESTES DE MÉDIAS
  # ==========================================
  nav_panel("Testes de Médias",
            layout_sidebar(
              sidebar = sidebar(
                title = tooltip(
                  span("Configuração do Teste ", icon("circle-info")),
                  "Use os Testes de Médias (Teste T ou Wilcoxon) APENAS quando for comparar dois (2) tratamentos únicos."
                ),
                
                tooltip(
                  uiOutput("ui_medias_resp"),
                  "A variável contínua de resposta."
                ),
                tooltip(
                  selectInput("transf_m", "Transformação:", choices = c("Nenhuma", "Log(y+1)", "Raiz(y+0.5)")),
                  "Se os testes de Normalidade ou Homocedasticidade falharem, tente transformar os dados antes de usar um teste não-paramétrico."
                ),
                tooltip(
                  uiOutput("ui_medias_fator"),
                  "O tratamento qualitativo. DEVE conter exatamente 2 níveis (ex: Fungicida vs Testemunha)."
                ),
                tooltip(
                  selectInput("tipo_t", "Amostras:", choices = c("Independentes", "Pareadas")),
                  "Independentes: unidades experimentais distintas. Pareadas: mesma unidade avaliada no tempo (antes e depois)."
                ),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("m_xlab", "Nome Eixo X:", value = "Tratamento"),
                textInput("m_ylab", "Nome Eixo Y:", value = "Resposta"),
                radioButtons("m_cor", "Paleta de Cores:", choices = c("Cores", "Preto e Branco"), inline = TRUE),
                grafico_estilo_ui("m")
              ),
              
              navset_card_underline(
                nav_panel("Gráfico de Efeitos",
                          plotOutput("plot_medias", height = "500px"),
                          exportPlotUI("export_medias")),
                nav_panel("Resultados Formais",
                          h5("Teste Paramétrico (Teste T)"), verbatimTextOutput("testet_res"), hr(),
                          h5("Teste Não-Paramétrico"), verbatimTextOutput("wilcoxon_res")),
                nav_panel("Diagnóstico de Pressupostos",
                          uiOutput("alerta_pressupostos_medias"),
                          layout_columns(
                            plotOutput("m_plot_homocedasticidade", height = "400px"),
                            plotOutput("m_plot_normalidade", height = "400px")
                          )
                )
              )
            )
  ),
  
  # ==========================================
  # ABA: ANOVA & ARRANJOS
  # ==========================================
  nav_panel("ANOVA & Arranjos",
            layout_sidebar(
              sidebar = sidebar(
                title = tooltip(
                  span("Configuração da ANOVA ", icon("circle-info")),
                  "Use a ANOVA para comparar médias de TRÊS (3) ou mais tratamentos."
                ),
                
                tooltip(
                  selectInput("design", "Delineamento:", choices = c("DIC", "DBC", "Fatorial (DIC)", "Fatorial (DBC)", "Parcelas Subdivididas (DBC)")),
                  "DIC: Condições homogêneas. DBC: Existe variação no ambiente controlada por blocos. Fatorial: Dois fatores cruzados."
                ),
                uiOutput("ui_anova_resp"),
                tooltip(
                  selectInput("transf_a", "Transformação:", choices = c("Nenhuma", "Log(y+1)", "Raiz(y+0.5)")),
                  "Utilize para corrigir violações na normalidade dos resíduos e estabilizar a variância."
                ),
                tooltip(
                  uiOutput("ui_anova_f1"),
                  "O seu principal tratamento (ex: Cultivares, Doses)."
                ),
                tooltip(
                  uiOutput("ui_anova_f2"),
                  "O segundo tratamento, se for um experimento Fatorial (ex: Condição de inoculação)."
                ),
                tooltip(
                  uiOutput("ui_anova_bloco"),
                  "Obrigatório para DBC ou Parcelas Subdivididas."
                ),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("a_xlab", "Nome Eixo X:", value = "Tratamento"),
                textInput("a_ylab", "Nome Eixo Y:", value = "Resposta"),
                radioButtons("a_cor", "Paleta de Cores:", choices = c("Cores", "Preto e Branco"), inline = TRUE),
                grafico_estilo_ui("a")
              ),
              
              navset_card_underline(
                nav_panel("Gráfico de Efeitos",
                          plotOutput("plot_anova", height = "500px"),
                          exportPlotUI("export_anova")),
                nav_panel("Resultados Formais",
                          h5("Quadro da ANOVA"), verbatimTextOutput("anova_res"), hr(),
                          h5("Comparação de Médias"),
                          selectInput("a_posthoc", "Teste Post-Hoc:", choices = c("Tukey" = "tukey", "Scott-Knott" = "scott_knott", "Dunnett (vs Testemunha)" = "dunnett")),
                          uiOutput("ui_anova_control"),
                          verbatimTextOutput("anova_posthoc_res")),
                nav_panel("Diagnóstico de Pressupostos",
                          uiOutput("alerta_pressupostos_anova"),
                          layout_columns(
                            plotOutput("a_plot_homocedasticidade", height = "400px"),
                            plotOutput("a_plot_normalidade", height = "400px")
                          )
                )
              )
            )
  ),
  
  # ==========================================
  # ABA: REGRESSÃO E CORRELAÇÃO
  # ==========================================
  nav_panel("Regressão & Correlação",
            layout_sidebar(
              sidebar = sidebar(
                title = tooltip(
                  span("Modelo de Regressão ", icon("circle-info")),
                  "Use para modelar a relação entre duas variáveis contínuas numéricas (ex: severidade da doença vs produtividade)."
                ),
                
                tooltip(
                  uiOutput("ui_reg_y"),
                  "Variável dependente (aquela que sofre o efeito)."
                ),
                tooltip(
                  uiOutput("ui_reg_x"),
                  "Variável independente ou preditora (aquela que causa o efeito)."
                ),
                uiOutput("ui_reg_group"),
                tooltip(
                  selectInput("grau_poly", "Grau do Polinômio:", choices = c("Linear (1)" = 1, "Quadrático (2)" = 2)),
                  "Linear se a relação for reta; Quadrático se houver um comportamento de curva (parábola)."
                ),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("r_xlab", "Nome Eixo X:", value = "Variável X"),
                textInput("r_ylab", "Nome Eixo Y:", value = "Variável Y"),
                radioButtons("r_cor", "Estilo:", choices = c("Cores", "Preto e Branco"), inline = TRUE),
                grafico_estilo_ui("r")
              ),
              
              navset_card_underline(
                nav_panel("Ajuste da Curva",
                          plotOutput("plot_regressao", height = "500px"),
                          exportPlotUI("export_regressao")),
                nav_panel("Resultados Formais",
                          h5("Correlação"), verbatimTextOutput("correlacao_res"), hr(),
                          h5("Resumo do Modelo de Regressão"), verbatimTextOutput("regressao_res"))
              )
            )
  ),
  
  # ==========================================
  # ABA: EPIDEMIOLOGIA (LONG FORMAT)
  # ==========================================
  nav_panel("Epidemiologia",
            layout_sidebar(
              sidebar = sidebar(
                title = "Análise Temporal da Doença",
                p(class = "text-muted", "Calcule a Área Abaixo da Curva de Progresso da Doença (AACPD) usando dados longitudinais."),
                tooltip(
                  selectInput("epi_y", "Variável de Severidade/Incidência (Y):", choices = NULL),
                  "A coluna com a nota de doença contínua (ex: severity, sev)."
                ),
                tooltip(
                  selectInput("epi_time", "Variável de Tempo (X):", choices = NULL),
                  "A coluna numérica que indica os dias ou semanas de avaliação (ex: day, tempo)."
                ),
                tooltip(
                  selectInput("epi_id", "Identificador da Parcela (ID):", choices = NULL),
                  "A coluna que identifica a repetição única (a planta ou parcela) que foi avaliada ao longo do tempo (ex: rep, parcela)."
                ),
                tooltip(
                  selectInput("epi_group", "Agrupar Gráfico por (Tratamento):", choices = "Nenhum"),
                  "Fator qualitativo para colorir as curvas e calcular as médias."
                ),
                actionButton("btn_calc_aacpd", "Calcular AACPD", class = "btn-primary w-100 mb-2", icon = icon("calculator")),
                uiOutput("epi_integrate_ui"),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("epi_xlab", "Nome Eixo X:", value = "Tempo"),
                textInput("epi_ylab", "Nome Eixo Y:", value = "Severidade"),
                radioButtons("epi_cor", "Paleta de Cores:", choices = c("Cores", "Preto e Branco"), inline = TRUE),
                grafico_estilo_ui("epi")
              ),
              
              navset_card_underline(
                nav_panel("Curva de Progresso da Doença",
                          plotOutput("plot_epi_curves", height = "500px"),
                          exportPlotUI("export_epi")),
                nav_panel("Tabela com AACPD (Resumo)",
                          DTOutput("tabela_aacpd"),
                          export_table_ui("epi_table"))
              )
            )
  ),
  
  # ==========================================
  # ABA: MODELOS MISTOS (LMM)
  # ==========================================
  nav_panel("Modelos Mistos (LMM)",
            layout_sidebar(
              sidebar = sidebar(
                title = tooltip(
                  span("Estrutura do LMM ", icon("circle-info")),
                  "Use LMM para dados hierárquicos ou de múltiplos locais/ensaios. Incorpora efeitos aleatórios para considerar a variabilidade da população."
                ),
                uiOutput("ui_mix_y"),
                tooltip(
                  uiOutput("ui_mix_fixo"),
                  "A variável preditora de interesse principal (o tratamento real sendo testado)."
                ),
                hr(),
                h6("Efeitos Aleatórios"),
                tooltip(
                  uiOutput("ui_mix_exp"),
                  "Variável de agrupamento superior. Geralmente o Local, Ano ou ID do Experimento."
                ),
                tooltip(
                  uiOutput("ui_mix_bloco"),
                  "Use se houver blocos estruturados dentro de cada experimento individual (Aninhamento)."
                ),
                hr(),
                h6("Configuração do Gráfico"),
                textInput("mix_xlab", "Nome Eixo X:", value = "Variável X"),
                textInput("mix_ylab", "Nome Eixo Y:", value = "Resposta Y"),
                grafico_estilo_ui("mix")
              ),
              
              navset_card_underline(
                nav_panel("Gráfico Multi-Experimentos",
                          p("Linhas cinzas: experimentos individuais | Linha preta: Tendência geral (Efeitos Fixos do LMM)"),
                          plotOutput("plot_mix_multi", height = "500px"),
                          exportPlotUI("export_mix")
                ),
                nav_panel("Resultados (lmer & Wald)",
                          verbatimTextOutput("mix_res")
                ),
                nav_panel("Diagnóstico (DHARMa)",
                          plotOutput("plot_mix_residuos", height = "600px")
                )
              )
            )
  ),
  
  # ==========================================
  # ABA: GLM
  # ==========================================
  nav_panel("GLM",
            layout_sidebar(
              sidebar = sidebar(
                title = tooltip(
                  span("Modelo Linear Generalizado ", icon("circle-info")),
                  "Use quando a resposta NÃO é normal e não pode ser corrigida com transformações."
                ),
                
                uiOutput("ui_glm_y"),
                uiOutput("ui_glm_x"),
                tooltip(
                  selectInput("glm_family", "Distribuição (Família):",
                              choices = c(
                                "Gaussian" = "gaussian",
                                "Poisson (Contagens)" = "poisson",
                                "Quasipoisson (Sobredispersão)" = "quasipoisson",
                                "Binomial Negativa (MASS)" = "negbin",
                                "Binomial (Proporções/Binário)" = "binomial"
                              )),
                  "Gaussian: numérico contínuo. Poisson: Número de ocorrências. Quasipoisson/Binomial Negativa: Contagens com sobredispersão."
                )
              ),
              
              navset_card_underline(
                nav_panel("Resumo do Modelo", verbatimTextOutput("glm_res")),
                nav_panel("Diagnósticos (Deviance)", plotOutput("plot_glm_diag", height = "500px"))
              )
            )
  ),
  
  # ==========================================
  # ABA: MULTIVARIADA (PCA)
  # ==========================================
  nav_panel("Multivariada (PCA)",
            layout_sidebar(
              sidebar = sidebar(
                title = "Análise Multivariada",
                p(class = "text-muted", "Análise de Componentes Principais (PCA)."),
                selectInput("pca_cols", "Variáveis Quantitativas:", choices = NULL, multiple = TRUE),
                checkboxInput("pca_center", "Centralizar Dados (Center)", value = TRUE),
                checkboxInput("pca_scale", "Padronizar Dados (Scale)", value = TRUE),
                selectInput("pca_color_var", "Agrupamento Visual (Fator):", choices = "Nenhum"),
                hr(),
                h6("Personalização do Biplot"),
                grafico_estilo_ui("pca")
              ),
              
              navset_card_underline(
                nav_panel("Biplot da PCA",
                          plotOutput("plot_pca_biplot", height = "500px"),
                          exportPlotUI("export_pca_biplot")),
                nav_panel("Scree Plot (Variância)",
                          plotOutput("plot_pca_scree", height = "400px"),
                          exportPlotUI("export_pca_scree")),
                nav_panel("Resumo Estatístico & Cargas",
                          verbatimTextOutput("pca_summary"),
                          DTOutput("pca_loadings_table"),
                          export_table_ui("pca_table"))
              )
            )
  ),
  
  # ==========================================
  # ABA: MAPA ESPACIAL
  # ==========================================
  nav_panel("Mapa Espacial",
            layout_sidebar(
              sidebar = sidebar(
                title = "Mapa Espacial",
                p(class = "text-muted", "Visualize a distribuição espacial de doenças em mapas interativos com leaflet."),
                selectInput("spat_lat", "Latitude (Num):", choices = NULL),
                selectInput("spat_lon", "Longitude (Num):", choices = NULL),
                selectInput("spat_resp", "Variável Resposta (Num):", choices = NULL),
                selectInput("spat_group", "Fator de Agrupamento (Cat, opcional):", choices = "Nenhum"),
                sliderInput("spat_radius_mult", "Multiplicador de Raio:", min = 1, max = 50, value = 10)
              ),
              navset_card_underline(
                nav_panel("Mapa Interativo",
                          leafletOutput("plot_spat_map", height = "600px")),
                nav_panel("Visualização dos Dados",
                          DTOutput("tabela_spat_dados"))
              )
            )
  ),
  
  # ==========================================
  # ABA: DOSE-RESPOSTA (EC50)
  # ==========================================
  nav_panel("Dose-Resposta (EC50)",
            layout_sidebar(
              sidebar = sidebar(
                title = "Sensibilidade e Dose-Resposta",
                p(class = "text-muted", "Ajuste curvas log-logísticas para cálculo de EC50."),
                selectInput("drc_x", "Dose / Concentração (X):", choices = NULL),
                selectInput("drc_y", "Inibição / Crescimento (Y):", choices = NULL),
                selectInput("drc_group", "Fator de Agrupamento (ex: Isolado):", choices = "Nenhum"),
                selectInput("drc_model", "Modelo:", choices = c("Log-Logístico 4 Parâmetros (LL.4)" = "LL.4", "Log-Logístico 3 Parâmetros (LL.3)" = "LL.3")),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("drc_xlab", "Nome Eixo X:", value = "Dose"),
                textInput("drc_ylab", "Nome Eixo Y:", value = "Inibição"),
                grafico_estilo_ui("drc")
              ),
              navset_card_underline(
                nav_panel("Curva Dose-Resposta",
                          plotOutput("plot_drc", height = "500px"),
                          exportPlotUI("export_drc")),
                nav_panel("Parâmetros do Modelo & EC50",
                          verbatimTextOutput("drc_summary"),
                          hr(),
                          h5("Valores de EC50"),
                          DTOutput("drc_ec50_table"),
                          export_table_ui("drc_table"))
              )
            )
  ),
  
  # ==========================================
  # ABA: CONCORDÂNCIA E CONFIABILIDADE
  # ==========================================
  nav_panel("Concordância",
            layout_sidebar(
              sidebar = sidebar(
                title = "Concordância e Confiabilidade",
                p(class = "text-muted", "Compare dois métodos de avaliação (ex: Visual vs Software) usando CCC de Lin e Bland-Altman."),
                selectInput("ccc_x", "Método 1 (X):", choices = NULL),
                selectInput("ccc_y", "Método 2 (Y):", choices = NULL),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("ccc_xlab", "Nome Eixo X:", value = "Método 1"),
                textInput("ccc_ylab", "Nome Eixo Y:", value = "Método 2"),
                grafico_estilo_ui("ccc")
              ),
              navset_card_underline(
                nav_panel("Gráfico de Concordância",
                          plotOutput("plot_ccc_scatter", height = "500px"),
                          exportPlotUI("export_ccc_scatter")),
                nav_panel("Gráfico de Bland-Altman",
                          plotOutput("plot_ccc_ba", height = "500px"),
                          exportPlotUI("export_ccc_ba")),
                nav_panel("Índices de Concordância",
                          verbatimTextOutput("ccc_results"))
              )
            )
  ),
  
  # ==========================================
  # ABA: META-ANÁLISE
  # ==========================================
  nav_panel("Meta-Análise",
            layout_sidebar(
              sidebar = sidebar(
                title = "Meta-Análise Básica",
                p(class = "text-muted", "Sintetize efeitos de múltiplos estudos usando modelos de efeitos aleatórios."),
                selectInput("meta_y", "Variável Resposta (Y):", choices = NULL),
                selectInput("meta_treat", "Fator de Tratamento:", choices = NULL),
                selectInput("meta_control", "Nível de Controle (Referência):", choices = NULL),
                selectInput("meta_active_treats", "Tratamentos Ativos (Comparação):", choices = NULL, multiple = TRUE),
                selectInput("meta_study", "Identificador do Estudo (ex: Local):", choices = NULL),
                hr(),
                h6("Personalização do Gráfico"),
                textInput("meta_xlab", "Nome Eixo X:", value = "Diferença de Médias"),
                grafico_estilo_ui("meta")
              ),
              navset_card_underline(
                nav_panel("Forest Plot",
                          plotOutput("plot_meta_forest", height = "600px"),
                          exportPlotUI("export_meta_forest")),
                nav_panel("Resumo do Modelo (rma)",
                          verbatimTextOutput("meta_summary")),
                nav_panel("Tabela por Estudo",
                          DTOutput("tabela_meta_estudos"),
                          export_table_ui("meta_table"))
              )
            )
  ),
  
  # ==========================================
  # ABA: CRÉDITOS
  # ==========================================
  nav_panel("Créditos",
            card(
              card_header("Créditos e Equipe", class = "bg-primary text-white"),
              card_body(
                h4("Plataforma de Análise de Dados"),
                p("Este projeto foi desenvolvido por engenheiros agrônomos e pesquisadores vinculados aos programas de pós-graduação da Universidade Federal de Viçosa (UFV), como parte das atividades da disciplina FIP606, a cargo do professor Emerson del Ponte."),
                hr(),
                p("Equipe envolvida:"),
                tags$ul(
                  tags$li(
                    "Enzo Agustin Pedraza – Universidade Federal de Viçosa (BR). Integrante do Laboratório de Epidemiologia da UFV. ",
                    tags$a(href = "https://www.linkedin.com/in/enzo-agustin-pedraza-6ab8b734a/", target = "_blank", "Link")
                  ),
                  tags$li(
                    "Gabriel José Degaspari – Universidade Federal de Viçosa (BR). Integrante do Laboratório de Nematologia da UFV. ",
                    tags$a(href = "https://www.linkedin.com/in/gabriel-jos%C3%A9-degaspari-2720a5263/", target = "_blank", "Link")
                  ),
                  tags$li(
                    "Prof. Emerson del Ponte – Orientador (FIP606 - UFV). ",
                    tags$a(href = "https://www.linkedin.com/in/emerson-m-del-ponte-61678ba1/?skipRedirect=true", target = "_blank", "Link")
                  )
                ),
                hr(),
                h5("Repositório do Projeto (GitHub):"),
                p(tags$a(href = "https://github.com/enzopedraza01", target = "_blank", "https://github.com/enzopedraza01")),
                hr(),
                p(tags$small("Construído com a linguagem R e o framework Shiny. Utiliza os pacotes tidyverse, lme4, multcomp, ScottKnott, factoextra, DHARMa, drc, leaflet, metafor, epiR e bslib para processamento analítico e estilização UI."))
              )
            )
  )
)

server <- function(input, output, session) {
  
  waiter_hide()
  
  dataset <- reactiveVal(NULL)
  dataset_edited <- reactiveVal(NULL)
  abas_disponiveis <- reactiveVal(NULL)
  status_msg <- reactiveVal("Aguardando link...")
  
  # Observador para buscar abas do Sheets
  observeEvent(input$fetch, {
    req(input$link)
    showNotification("Buscando abas...", type = "message")
    tryCatch({
      nomes <- sheet_names(input$link)
      abas_disponiveis(nomes)
      status_msg("Abas encontradas!")
    }, error = function(e) {
      status_msg("❌ O Google bloqueou o acesso.")
      showNotification("ERRO: A planilha está como 'Restrita'.", type = "error")
    })
  })
  
  # Função para limpar e achatar list-columns e converter células complexas
  sanitizar_dataframe <- function(df) {
    if (is.null(df) || !is.data.frame(df)) return(df)
    
    # Percorrer cada coluna
    for (col in colnames(df)) {
      col_val <- df[[col]]
      
      # 1. Se for uma coluna do tipo list (list-column)
      if (is.list(col_val)) {
        # Achatar a lista de forma segura
        flat_val <- suppressWarnings(sapply(col_val, function(x) {
          if (is.null(x) || length(x) == 0) {
            return(NA_character_)
          } else if (length(x) > 1) {
            return(paste(as.character(x), collapse = ", "))
          } else {
            val <- tryCatch({ as.character(x) }, error = function(e) NA_character_)
            if (length(val) == 0) return(NA_character_)
            return(val)
          }
        }))
        
        # Tenta converter para numérico se for possível sem introduzir novos NAs
        flat_num <- suppressWarnings(as.numeric(flat_val))
        if (sum(is.na(flat_num)) == sum(is.na(flat_val))) {
          df[[col]] <- flat_num
        } else {
          df[[col]] <- flat_val
        }
      }
      
      # 2. Se for uma classe complexa ou não-suportada, coerção para character
      else if (!is.vector(col_val) && !is.factor(col_val) && !is.matrix(col_val) && !inherits(col_val, "Date") && !inherits(col_val, "POSIXt")) {
        df[[col]] <- as.character(col_val)
      }
    }
    
    # 3. Remover atributos complexos e forçar classes padrão
    class(df) <- c("tbl_df", "tbl", "data.frame")
    return(df)
  }

  output$sheet_selector <- renderUI({ req(abas_disponiveis()); selectInput("aba_selecionada", "Selecione a Aba:", choices = abas_disponiveis()) })
  output$load_btn <- renderUI({ req(abas_disponiveis()); actionButton("load", "Carregar Dados da Aba", class = "btn-success", icon = icon("table")) })
  
  # Carregar dados
  observeEvent(input$load, {
    req(input$link, input$aba_selecionada)
    showNotification("Importando dados...", type = "message")
    
    # Tenta carregar os dados de forma normal primeiro
    df <- tryCatch({
      read_sheet(input$link, sheet = input$aba_selecionada) %>% as_tibble()
    }, error = function(e) {
      # Fallback de segurança: se falhar, tenta ler tudo como caractere para evitar crashes de tipos
      showNotification("Erro na leitura padrão. Tentando carregamento de fallback como texto...", type = "warning", duration = 5)
      tryCatch({
        df_char <- read_sheet(input$link, sheet = input$aba_selecionada, col_types = "c") %>% as_tibble()
        # Converte tipos dinamicamente no R
        type.convert(df_char, as.is = TRUE)
      }, error = function(e2) {
        NULL
      })
    })
    
    if (is.null(df) || nrow(df) == 0) {
      status_msg("❌ Erro no carregamento.")
      showNotification("Não foi possível carregar a planilha. Verifique a aba ou a conexão.", type = "error", duration = 8)
      return(NULL)
    }
    
    # Sanitização crítica para evitar que list-columns derrubem o DT/Shiny
    df <- tryCatch({
      sanitizar_dataframe(df)
    }, error = function(e) {
      df
    })
    
    dataset(df)
    status_msg(paste("✅ Dados carregados da aba:", input$aba_selecionada))
  })
  
  output$import_status <- renderUI({ tags$b(status_msg(), style = ifelse(str_detect(status_msg(), "✅"), "color: green;", "color: gray;")) })
  
  # Inicializa o dataset editado quando o raw é carregado
  observeEvent(dataset(), {
    dataset_edited(dataset())
  })
  
  # Funções auxiliares para listagem dinâmica de colunas
  get_num_vars <- function(df) { if(is.null(df)) return(character(0)); names(df)[sapply(df, is.numeric)] }
  get_all_vars <- function(df) { if(is.null(df)) return(character(0)); names(df) }
  get_factor_vars <- function(df) { if(is.null(df)) return(character(0)); names(df)[sapply(df, function(x) is.factor(x) || is.character(x))] }
  
  # Atualizar os inputs de Data Wrangling e dos Novos Módulos
  observe({
    req(dataset())
    df <- dataset_edited()
    num_cols <- get_num_vars(df)
    all_cols <- get_all_vars(df)
    factor_cols <- get_factor_vars(df)
    
    updateSelectInput(session, "wran_to_factor", choices = num_cols)
    updateSelectInput(session, "wran_factor_col", choices = factor_cols)
    updateSelectInput(session, "wran_filter_col", choices = all_cols)
    
    # Mapa Espacial - Seleção automática inteligente baseada em padrões de nomes
    find_match <- function(cols, patterns) {
      for (pat in patterns) {
        match_idx <- which(str_detect(tolower(cols), pat))
        if (length(match_idx) > 0) return(cols[match_idx[1]])
      }
      if (length(cols) > 0) return(cols[1]) else return(NULL)
    }
    
    default_lat <- find_match(num_cols, c("^lat$", "^latitude$", "lat", "latitude"))
    default_lon <- find_match(num_cols, c("^lon$", "^lng$", "^longitude$", "lon", "lng", "longitude"))
    default_resp <- find_match(num_cols, c("^sev$", "^severidade$", "^severity$", "^inc$", "^incidencia$", "^incidence$", "sev", "inc"))
    
    updateSelectInput(session, "spat_lat", choices = num_cols, selected = default_lat)
    updateSelectInput(session, "spat_lon", choices = num_cols, selected = default_lon)
    updateSelectInput(session, "spat_resp", choices = num_cols, selected = default_resp)
    updateSelectInput(session, "spat_group", choices = c("Nenhum", all_cols))
    
    # Dose-Resposta
    updateSelectInput(session, "drc_x", choices = all_cols)
    updateSelectInput(session, "drc_y", choices = num_cols)
    updateSelectInput(session, "drc_group", choices = c("Nenhum", factor_cols))
    
    # Concordância
    updateSelectInput(session, "ccc_x", choices = num_cols)
    updateSelectInput(session, "ccc_y", choices = num_cols)
    
    # Meta-Análise
    updateSelectInput(session, "meta_y", choices = num_cols)
    updateSelectInput(session, "meta_treat", choices = all_cols)
    updateSelectInput(session, "meta_study", choices = all_cols)
  })
  
  # Atualizar controle na Meta-Análise
  observe({
    req(dataset_edited(), input$meta_treat)
    lvls <- levels(as.factor(dataset_edited()[[input$meta_treat]]))
    updateSelectInput(session, "meta_control", choices = lvls)
  })
  
  # Atualizar tratamentos ativos na Meta-Análise (excluindo o controle selecionado)
  observe({
    req(dataset_edited(), input$meta_treat, input$meta_control)
    lvls <- levels(as.factor(dataset_edited()[[input$meta_treat]]))
    active_choices <- setdiff(lvls, input$meta_control)
    updateSelectInput(session, "meta_active_treats", choices = active_choices, selected = active_choices)
  })
  
  # UI Dinâmica para renomear os níveis de um fator
  output$wran_levels_ui <- renderUI({
    req(dataset_edited(), input$wran_factor_col)
    col <- input$wran_factor_col
    levels_list <- levels(as.factor(dataset_edited()[[col]]))
    if(length(levels_list) == 0) return(p("Nenhum nível encontrado."))
    tagList(
      lapply(levels_list, function(lvl) {
        textInput(paste0("lvl_", lvl), paste("Nível:", lvl), value = lvl)
      })
    )
  })
  
  # Ação: Converter para Fator
  observeEvent(input$btn_to_factor, {
    req(dataset_edited(), input$wran_to_factor)
    df <- dataset_edited()
    for(col in input$wran_to_factor) {
      df[[col]] <- as.factor(df[[col]])
    }
    dataset_edited(df)
    showNotification("Coluna(s) convertida(s) para Fator!", type = "message")
  })
  
  # Ação: Renomear Níveis
  observeEvent(input$btn_rename_levels, {
    req(dataset_edited(), input$wran_factor_col)
    col <- input$wran_factor_col
    df <- dataset_edited()
    levels_list <- levels(as.factor(df[[col]]))
    
    new_levels <- sapply(levels_list, function(lvl) {
      val <- input[[paste0("lvl_", lvl)]]
      if (is.null(val) || val == "") lvl else val
    })
    
    df[[col]] <- factor(df[[col]])
    levels(df[[col]]) <- new_levels
    dataset_edited(df)
    showNotification("Rótulos dos níveis aplicados!", type = "message")
  })
  
  # Ação: Aplicar Filtro por Expressão
  observeEvent(input$btn_apply_filter, {
    req(dataset_edited(), input$wran_filter_col, input$wran_filter_op, input$wran_filter_val)
    df <- dataset_edited()
    col <- input$wran_filter_col
    op <- input$wran_filter_op
    val <- input$wran_filter_val
    
    col_class <- class(df[[col]])
    if("numeric" %in% col_class || "integer" %in% col_class) {
      val_parsed <- as.numeric(val)
      if(is.na(val_parsed)) {
        showNotification("O valor deve ser numérico para esta coluna.", type = "error")
        return()
      }
    } else {
      val_parsed <- val
    }
    
    df_new <- tryCatch({
      if (op == "==") {
        df %>% dplyr::filter(.data[[col]] == val_parsed)
      } else if (op == "!=") {
        df %>% dplyr::filter(.data[[col]] != val_parsed)
      } else if (op == ">") {
        df %>% dplyr::filter(.data[[col]] > val_parsed)
      } else if (op == "<") {
        df %>% dplyr::filter(.data[[col]] < val_parsed)
      } else if (op == ">=") {
        df %>% dplyr::filter(.data[[col]] >= val_parsed)
      } else if (op == "<=") {
        df %>% dplyr::filter(.data[[col]] <= val_parsed)
      } else if (op == "Contém") {
        df %>% dplyr::filter(str_detect(as.character(.data[[col]]), val_parsed))
      }
    }, error = function(e) {
      showNotification(paste("Erro ao filtrar:", e$message), type = "error")
      NULL
    })
    
    if(!is.null(df_new)) {
      dataset_edited(df_new)
      showNotification("Filtro aplicado com sucesso!", type = "message")
    }
  })
  
  # Ação: Excluir Linhas Selecionadas na Tabela
  observeEvent(input$btn_exclude_selected, {
    req(dataset_edited())
    selected_rows <- input$tabela_dados_rows_selected
    if(length(selected_rows) == 0) {
      showNotification("Selecione uma ou mais linhas na tabela de 'Dados Brutos' primeiro.", type = "warning")
      return()
    }
    df <- dataset_edited()
    df_new <- df[-selected_rows, ]
    dataset_edited(df_new)
    showNotification(paste(length(selected_rows), "linhas excluídas!"), type = "message")
  })
  
  # Ação: Resetar Dataset
  observeEvent(input$btn_reset_data, {
    req(dataset())
    dataset_edited(dataset())
    showNotification("Base restaurada para o estado original importado.", type = "message")
  })
  
  # Fluxo de Exportação da Tabela Editada
  export_table_server("wran_table", input, output, data_reactive = dataset_edited, filename_prefix = "dados_plataforma")
  
  # === SERVER: EDA ===
  output$ui_eda_resp <- renderUI({ selectInput("eda_resp", "Variável Resposta (Num):", choices = get_num_vars(dataset_edited())) })
  output$ui_eda_fator <- renderUI({ selectInput("eda_fator", "Agrupar por (Cat):", choices = c("Nenhum", get_all_vars(dataset_edited()))) })
  
  output$tabela_dados <- renderDT({ req(dataset_edited()); datatable(dataset_edited(), selection = 'multiple', options = list(pageLength = 10, scrollX = TRUE)) })
  
  eda_summary_reactive <- reactive({
    req(dataset_edited(), input$eda_resp); df <- dataset_edited(); resp <- input$eda_resp
    if(!is.null(input$eda_fator) && input$eda_fator != "Nenhum") {
      resumo <- df %>% group_by(.data[[input$eda_fator]]) %>% summarise(N = n(), Media = round(mean(.data[[resp]], na.rm=T),3), DP = round(sd(.data[[resp]], na.rm=T),3), Min = min(.data[[resp]], na.rm=T), Max = max(.data[[resp]], na.rm=T))
    } else {
      resumo <- df %>% summarise(N = n(), Media = round(mean(.data[[resp]], na.rm=T),3), DP = round(sd(.data[[resp]], na.rm=T),3), Min = min(.data[[resp]], na.rm=T), Max = max(.data[[resp]], na.rm=T))
    }
    resumo
  })
  output$tabela_descritiva <- renderDT({ datatable(eda_summary_reactive(), options = list(dom = 't', scrollX = TRUE)) })
  export_table_server("eda_table", input, output, data_reactive = eda_summary_reactive, filename_prefix = "resumo_eda")
  
  # === SERVER: TESTES DE MÉDIAS ===
  output$ui_medias_resp <- renderUI({ selectInput("m_resp", "Resposta (Num):", choices = get_num_vars(dataset_edited())) })
  output$ui_medias_fator <- renderUI({ selectInput("m_fator", "Grupo:", choices = get_all_vars(dataset_edited())) })
  
  modelo_medias <- reactive({
    req(dataset_edited(), input$m_resp, input$m_fator)
    df <- dataset_edited()
    df[[input$m_resp]] <- as.numeric(as.character(df[[input$m_resp]]))
    if(length(unique(na.omit(df[[input$m_fator]]))) != 2) return(NULL)
    df$Y_transf <- aplicar_transformacao(df[[input$m_resp]], input$transf_m)
    lm(as.formula(paste("Y_transf ~", input$m_fator)), data = df)
  })
  
  output$alerta_pressupostos_medias <- renderUI({
    mod <- modelo_medias()
    if(is.null(mod)) return(div(class = "alert alert-warning", "O fator selecionado deve conter exatamente 2 níveis."))
    p_shap <- shapiro.test(resid(mod))$p.value
    p_lev <- car::leveneTest(mod)$`Pr(>F)`[1]
    div(class = ifelse(p_shap>0.05 & p_lev>0.05, "alert alert-success", "alert alert-danger"), sprintf("Shapiro: p = %.4f | Levene: p = %.4f", p_shap, p_lev))
  })
  
  output$m_plot_homocedasticidade <- renderPlot({ req(modelo_medias()); df_diag <- data.frame(Fitted = fitted(modelo_medias()), Residuals = resid(modelo_medias())); ggplot(df_diag, aes(x = Fitted, y = Residuals)) + geom_point() + geom_hline(yintercept=0, linetype="dashed", color="red") + theme_minimal() })
  output$m_plot_normalidade <- renderPlot({ req(modelo_medias()); df_diag <- data.frame(Residuals = resid(modelo_medias())); ggplot(df_diag, aes(sample = Residuals)) + stat_qq() + stat_qq_line(color="red", linetype="dashed") + theme_minimal() })
  
  output$testet_res <- renderPrint({ 
    req(dataset_edited(), input$m_resp, input$m_fator)
    df <- dataset_edited()
    df[[input$m_resp]] <- as.numeric(as.character(df[[input$m_resp]]))
    df <- df %>% mutate(Y_transf = aplicar_transformacao(.data[[input$m_resp]], input$transf_m))
    
    niveis <- as.character(unique(na.omit(df[[input$m_fator]])))
    if(length(niveis) != 2) return("O fator deve ter exatamente 2 níveis para este teste.")
    
    is_pareado <- (input$tipo_t == "Pareadas")
    if (is_pareado) {
      df_pairs <- df %>%
        dplyr::select(Y_transf, Fator = !!sym(input$m_fator)) %>%
        dplyr::filter(!is.na(Y_transf)) %>%
        dplyr::group_by(Fator) %>%
        dplyr::mutate(pair_idx = row_number()) %>%
        dplyr::ungroup() %>%
        tidyr::pivot_wider(names_from = Fator, values_from = Y_transf) %>%
        na.omit()
      
      if (nrow(df_pairs) < 2) {
        return("❌ ERRO: Observações pareadas insuficientes após remoção de valores ausentes (NAs).")
      }
      
      g1 <- df_pairs[[niveis[1]]]
      g2 <- df_pairs[[niveis[2]]]
    } else {
      g1 <- df$Y_transf[df[[input$m_fator]] == niveis[1]]
      g2 <- df$Y_transf[df[[input$m_fator]] == niveis[2]]
      g1 <- na.omit(g1)
      g2 <- na.omit(g2)
    }
    
    t.test(x = g1, y = g2, paired = is_pareado)
  })
  
  output$wilcoxon_res <- renderPrint({ 
    req(dataset_edited(), input$m_resp, input$m_fator)
    df <- dataset_edited()
    df[[input$m_resp]] <- as.numeric(as.character(df[[input$m_resp]]))
    df <- df %>% mutate(Y_transf = aplicar_transformacao(.data[[input$m_resp]], input$transf_m))
    
    niveis <- as.character(unique(na.omit(df[[input$m_fator]])))
    if(length(niveis) != 2) return("O fator deve ter exatamente 2 níveis para este teste.")
    
    is_pareado <- (input$tipo_t == "Pareadas")
    if (is_pareado) {
      df_pairs <- df %>%
        dplyr::select(Y_transf, Fator = !!sym(input$m_fator)) %>%
        dplyr::filter(!is.na(Y_transf)) %>%
        dplyr::group_by(Fator) %>%
        dplyr::mutate(pair_idx = row_number()) %>%
        dplyr::ungroup() %>%
        tidyr::pivot_wider(names_from = Fator, values_from = Y_transf) %>%
        na.omit()
      
      if (nrow(df_pairs) < 2) {
        return("❌ ERRO: Observações pareadas insuficientes após remoção de valores ausentes (NAs).")
      }
      
      g1 <- df_pairs[[niveis[1]]]
      g2 <- df_pairs[[niveis[2]]]
    } else {
      g1 <- df$Y_transf[df[[input$m_fator]] == niveis[1]]
      g2 <- df$Y_transf[df[[input$m_fator]] == niveis[2]]
      g1 <- na.omit(g1)
      g2 <- na.omit(g2)
    }
    
    wilcox.test(x = g1, y = g2, paired = is_pareado)
  })
  
  plot_medias_reactive <- reactive({
    req(dataset_edited(), input$m_resp, input$m_fator)
    df <- dataset_edited()
    df[[input$m_resp]] <- as.numeric(as.character(df[[input$m_resp]]))
    df <- df %>% mutate(Y_plot = aplicar_transformacao(.data[[input$m_resp]], input$transf_m))
    p <- ggplot(df, aes(x = as.factor(.data[[input$m_fator]]), y = Y_plot, fill = as.factor(.data[[input$m_fator]]))) +
      geom_boxplot(alpha=0.7) +
      labs(x=input$m_xlab, y=input$m_ylab, title = "Teste de Médias") +
      theme_minimal()
    
    if(input$m_cor == "Preto e Branco") p <- p + scale_fill_grey()
    
    p <- aplicar_estilo_grafico(p, input$m_font_family, input$m_font_title, input$m_font_axes, input$m_font_legend, as.numeric(input$m_font_rot_x), input$m_show_title, input$m_show_legend)
    p
  })
  
  output$plot_medias <- renderPlot({ plot_medias_reactive() })
  exportPlotServer("export_medias", plot_medias_reactive, "teste_medias")
  
  # === SERVER: ANOVA ===
  output$ui_anova_resp <- renderUI({ selectInput("a_resp", "Resposta (Num):", choices = get_num_vars(dataset_edited())) })
  output$ui_anova_f1 <- renderUI({ selectInput("a_f1", "Fator 1 / Parcela:", choices = get_all_vars(dataset_edited())) })
  output$ui_anova_f2 <- renderUI({ req(input$design); if(str_detect(input$design, "Fatorial|Subdivididas")) selectInput("a_f2", "Fator 2 / Subparcela:", choices = get_all_vars(dataset_edited())) })
  output$ui_anova_bloco <- renderUI({ req(input$design); if(str_detect(input$design, "DBC")) selectInput("a_bloco", "Bloco:", choices = get_all_vars(dataset_edited())) })
  
  # Atualiza as escolhas de controle para o teste Dunnett
  observe({
    req(dataset_edited(), input$a_f1)
    levels_f1 <- levels(as.factor(dataset_edited()[[input$a_f1]]))
    updateSelectInput(session, "a_control", choices = levels_f1)
  })
  
  output$ui_anova_control <- renderUI({
    req(input$a_posthoc)
    if (input$a_posthoc == "dunnett") {
      selectInput("a_control", "Selecionar Testemunha (Controle):", choices = NULL)
    }
  })
  
  modelo_anova <- reactive({
    req(dataset_edited(), input$a_resp, input$a_f1)
    df <- dataset_edited()
    df[[input$a_resp]] <- as.numeric(as.character(df[[input$a_resp]]))
    df <- df %>% mutate(Y_transf = aplicar_transformacao(.data[[input$a_resp]], input$transf_a))
    
    df[[input$a_f1]] <- as.factor(df[[input$a_f1]])
    if(!is.null(input$a_f2) && input$a_f2 != "") df[[input$a_f2]] <- as.factor(df[[input$a_f2]])
    if(!is.null(input$a_bloco) && input$a_bloco != "") df[[input$a_bloco]] <- as.factor(df[[input$a_bloco]])
    
    form_str <- case_when(
      input$design == "DIC" ~ paste("Y_transf ~", input$a_f1),
      input$design == "DBC" ~ paste("Y_transf ~", input$a_f1, "+", input$a_bloco),
      input$design == "Fatorial (DIC)" ~ paste("Y_transf ~", input$a_f1, "*", input$a_f2),
      input$design == "Fatorial (DBC)" ~ paste("Y_transf ~", input$a_f1, "*", input$a_f2, "+", input$a_bloco),
      input$design == "Parcelas Subdivididas (DBC)" ~ paste("Y_transf ~", input$a_f1, "*", input$a_f2, "+ Error(", input$a_bloco, "/", input$a_f1, ")")
    )
    aov(as.formula(form_str), data = df)
  })
  
  output$alerta_pressupostos_anova <- renderUI({
    req(modelo_anova(), input$design)
    if(input$design == "Parcelas Subdivididas (DBC)") return(div(class = "alert alert-warning", "A extração clássica de resíduos não se aplica a split-plots no aov(). Avalie no LMM."))
    
    mod <- modelo_anova()
    p_shap <- shapiro.test(resid(mod))$p.value
    
    df_temp <- dataset_edited()
    df_temp[[input$a_resp]] <- as.numeric(as.character(df_temp[[input$a_resp]]))
    df_temp$Y_transf <- aplicar_transformacao(df_temp[[input$a_resp]], input$transf_a)
    
    fatores_modelo <- if(str_detect(input$design, "Fatorial")) {
      paste("as.factor(", input$a_f1, ") * as.factor(", input$a_f2, ")")
    } else {
      paste("as.factor(", input$a_f1, ")")
    }
    form_lev <- as.formula(paste("Y_transf ~", fatores_modelo))
    
    p_lev <- tryCatch({car::leveneTest(form_lev, data = df_temp)$`Pr(>F)`[1]}, error = function(e) NA)
    p_bart <- tryCatch({bartlett.test(as.formula(paste("Y_transf ~ as.factor(", input$a_f1, ")")), data = df_temp)$p.value}, error = function(e) NA)
    
    status_shap <- if(p_shap > 0.05) "✅ Normal" else "❌ Não-Normal"
    status_lev <- if(is.na(p_lev)) "Erro no cálculo" else if(p_lev > 0.05) "✅ Homocedástico" else "❌ Heterocedástico"
    status_bart <- if(is.na(p_bart)) "" else if(p_bart > 0.05) "✅ Homocedástico" else "❌ Heterocedástico"
    
    cor_alerta <- if(p_shap > 0.05 && (!is.na(p_lev) && p_lev > 0.05)) "alert-success" else "alert-danger"
    
    div(class = paste("alert", cor_alerta),
        h6("Testes Formais de Pressupostos:"),
        sprintf("Shapiro-Wilk (Normalidade): p = %.4f %s", p_shap, status_shap), br(),
        if(!is.na(p_lev)) HTML(sprintf("Levene (Variância): p = %.4f %s", p_lev, status_lev)),
        if(!is.na(p_bart) && !str_detect(input$design, "Fatorial")) HTML(sprintf("<br>Bartlett (Variância): p = %.4f %s", p_bart, status_bart))
    )
  })
  
  output$a_plot_homocedasticidade <- renderPlot({ req(modelo_anova(), input$design); if(input$design != "Parcelas Subdivididas (DBC)") { df_diag <- data.frame(Fitted = fitted(modelo_anova()), Residuals = resid(modelo_anova())); ggplot(df_diag, aes(x = Fitted, y = Residuals)) + geom_point() + geom_hline(yintercept = 0, color="red", linetype="dashed") + theme_minimal() } })
  output$a_plot_normalidade <- renderPlot({ req(modelo_anova(), input$design); if(input$design != "Parcelas Subdivididas (DBC)") { df_diag <- data.frame(Residuals = resid(modelo_anova())); ggplot(df_diag, aes(sample = Residuals)) + stat_qq() + stat_qq_line(color="red", linetype="dashed") + theme_minimal() } })
  output$anova_res <- renderPrint({ req(modelo_anova()); summary(modelo_anova()) })
  
  output$anova_posthoc_res <- renderPrint({
    req(modelo_anova(), input$a_posthoc)
    if (input$design == "Parcelas Subdivididas (DBC)") return("Para Parcelas Subdivididas, o teste post-hoc requer desdobramento específico no R.")
    
    if (input$a_posthoc == "tukey") {
      print(HSD.test(modelo_anova(), input$a_f1, console = FALSE)$groups)
    } else if (input$a_posthoc == "scott_knott") {
      sk <- ScottKnott::SK(modelo_anova(), which = input$a_f1)
      print(summary(sk))
    } else if (input$a_posthoc == "dunnett") {
      req(input$a_control)
      
      df_relevel <- dataset_edited()
      df_relevel[[input$a_resp]] <- as.numeric(as.character(df_relevel[[input$a_resp]]))
      df_relevel <- df_relevel %>% mutate(Y_transf = aplicar_transformacao(.data[[input$a_resp]], input$transf_a))
      df_relevel[[input$a_f1]] <- relevel(as.factor(df_relevel[[input$a_f1]]), ref = input$a_control)
      if(!is.null(input$a_f2) && input$a_f2 != "") df_relevel[[input$a_f2]] <- as.factor(df_relevel[[input$a_f2]])
      if(!is.null(input$a_bloco) && input$a_bloco != "") df_relevel[[input$a_bloco]] <- as.factor(df_relevel[[input$a_bloco]])
      
      form_str <- case_when(
        input$design == "DIC" ~ paste("Y_transf ~", input$a_f1),
        input$design == "DBC" ~ paste("Y_transf ~", input$a_f1, "+", input$a_bloco),
        input$design == "Fatorial (DIC)" ~ paste("Y_transf ~", input$a_f1, "*", input$a_f2),
        input$design == "Fatorial (DBC)" ~ paste("Y_transf ~", input$a_f1, "*", input$a_f2, "+", input$a_bloco)
      )
      
      fit_relevel <- aov(as.formula(form_str), data = df_relevel)
      args <- list()
      args[[input$a_f1]] <- "Dunnett"
      
      dun <- tryCatch({
        glht(fit_relevel, linfct = do.call(mcp, args))
      }, error = function(e) {
        glht(fit_relevel, linfct = eval(parse(text = paste0("mcp(", input$a_f1, " = 'Dunnett')"))))
      })
      print(summary(dun))
    }
  })
  
  plot_anova_reactive <- reactive({
    req(dataset_edited(), input$a_resp, input$a_f1)
    df <- dataset_edited()
    df[[input$a_resp]] <- as.numeric(as.character(df[[input$a_resp]]))
    df <- df %>% mutate(Y_plot = aplicar_transformacao(.data[[input$a_resp]], input$transf_a))
    p <- ggplot(df, aes(x = as.factor(.data[[input$a_f1]]), y = Y_plot)) +
      labs(x=input$a_xlab, y=input$a_ylab, title = "ANOVA: Gráfico de Efeitos") +
      theme_minimal()
    
    if(str_detect(input$design, "Fatorial|Subdivididas") && !is.null(input$a_f2)) {
      p = p + geom_boxplot(aes(fill = as.factor(.data[[input$a_f2]])), alpha=0.7)
      if(input$a_cor == "Preto e Branco") p <- p + scale_fill_grey()
    } else {
      p = p + geom_boxplot(aes(fill = as.factor(.data[[input$a_f1]])), alpha=0.7)
      if(input$a_cor == "Preto e Branco") p <- p + scale_fill_grey()
    }
    
    p <- aplicar_estilo_grafico(p, input$a_font_family, input$a_font_title, input$a_font_axes, input$a_font_legend, as.numeric(input$a_font_rot_x), input$a_show_title, input$a_show_legend)
    p
  })
  
  output$plot_anova <- renderPlot({ plot_anova_reactive() })
  exportPlotServer("export_anova", plot_anova_reactive, "anova_grafico")
  
  # === SERVER: REGRESSÃO ===
  output$ui_reg_y <- renderUI({ selectInput("r_y", "Variável Resposta (Y):", choices = get_num_vars(dataset_edited())) })
  output$ui_reg_x <- renderUI({ selectInput("r_x", "Variável Preditora (X):", choices = get_num_vars(dataset_edited())) })
  output$ui_reg_group <- renderUI({ selectInput("r_group", "Agrupar por (Fator, opcional):", choices = c("Nenhum", get_all_vars(dataset_edited()))) })
  
  output$correlacao_res <- renderPrint({ 
    req(dataset_edited(), input$r_y, input$r_x)
    df <- dataset_edited()
    
    # Forçar conversão das colunas para numérico
    x_val <- as.numeric(as.character(df[[input$r_x]]))
    y_val <- as.numeric(as.character(df[[input$r_y]]))
    
    if (input$r_group != "Nenhum" && input$r_group %in% colnames(df)) {
      grp_val <- df[[input$r_group]]
      df_temp <- data.frame(X = x_val, Y = y_val, Group = grp_val) %>% na.omit()
      
      cat("--- CORRELAÇÃO DE PEARSON AGRUPADA POR:", input$r_group, "---\n\n")
      by_group <- df_temp %>%
        group_by(Group) %>%
        summarise(
          r = tryCatch(cor(X, Y, method = "pearson"), error = function(e) NA),
          p_value = tryCatch(cor.test(X, Y, method = "pearson")$p.value, error = function(e) NA),
          N = n(),
          .groups = "drop"
        )
      print(as.data.frame(by_group))
    } else {
      df_temp <- data.frame(X = x_val, Y = y_val) %>% na.omit()
      cat("--- CORRELAÇÃO GLOBAL ---\n\n")
      print(cor.test(df_temp$X, df_temp$Y, method = "pearson"))
    }
  })
  
  output$regressao_res <- renderPrint({ 
    req(dataset_edited(), input$r_y, input$r_x, input$grau_poly)
    df <- dataset_edited()
    
    x_val <- as.numeric(as.character(df[[input$r_x]]))
    y_val <- as.numeric(as.character(df[[input$r_y]]))
    
    if (input$r_group != "Nenhum" && input$r_group %in% colnames(df)) {
      grp_val <- df[[input$r_group]]
      df_temp <- data.frame(X = x_val, Y = y_val, Group = grp_val) %>% na.omit()
      
      cat("--- REGRESSÕES LINEARES AGRUPADAS POR:", input$r_group, "---\n\n")
      groups <- unique(df_temp$Group)
      for (g in groups) {
        cat("\n=========================================\n")
        cat("GRUPO:", as.character(g), "\n")
        cat("=========================================\n")
        d_sub <- df_temp %>% filter(Group == g)
        if (nrow(d_sub) >= 3) {
          form <- if(input$grau_poly == 1) "Y ~ X" else "Y ~ poly(X, 2, raw=TRUE)"
          fit <- tryCatch(lm(as.formula(form), data = d_sub), error = function(e) NULL)
          if (!is.null(fit)) {
            print(summary(fit))
          } else {
            cat("Erro ao ajustar o modelo para este grupo.\n")
          }
        } else {
          cat("Observações insuficientes para este grupo.\n")
        }
      }
    } else {
      df_temp <- data.frame(X = x_val, Y = y_val) %>% na.omit()
      form <- if(input$grau_poly == 1) "Y ~ X" else "Y ~ poly(X, 2, raw=TRUE)"
      fit <- tryCatch(lm(as.formula(form), data = df_temp), error = function(e) NULL)
      if (!is.null(fit)) {
        print(summary(fit))
      } else {
        cat("Erro ao ajustar o modelo global.\n")
      }
    }
  })
  
  plot_regressao_reactive <- reactive({
    req(dataset_edited(), input$r_y, input$r_x, input$grau_poly)
    df <- dataset_edited()
    
    x_val <- as.numeric(as.character(df[[input$r_x]]))
    y_val <- as.numeric(as.character(df[[input$r_y]]))
    
    form_plot <- if(input$grau_poly == 1) y ~ x else y ~ poly(x, 2, raw=TRUE)
    
    if (input$r_group != "Nenhum" && input$r_group %in% colnames(df)) {
      grp_val <- df[[input$r_group]]
      df_temp <- data.frame(X = x_val, Y = y_val, Group = grp_val) %>% na.omit()
      
      labels_df <- df_temp %>%
        group_by(Group) %>%
        summarise(
          r_val = tryCatch(cor(X, Y, method = "pearson"), error = function(e) NA),
          x_pos = mean(X, na.rm = TRUE),
          y_pos = mean(Y, na.rm = TRUE),
          .groups = "drop"
        )
      
      for (i in 1:nrow(labels_df)) {
        grp <- labels_df$Group[i]
        d_sub <- df_temp %>% filter(Group == grp)
        if (nrow(d_sub) >= 2) {
          form_lm <- if(input$grau_poly == 1) "Y ~ X" else "Y ~ poly(X, 2, raw=TRUE)"
          fit <- tryCatch(lm(as.formula(form_lm), data = d_sub), error = function(e) NULL)
          if (!is.null(fit)) {
            labels_df$y_pos[i] <- predict(fit, newdata = data.frame(X = labels_df$x_pos[i]))
          }
        }
      }
      
      labels_df <- labels_df %>%
        mutate(label = ifelse(is.na(r_val), "", sprintf("r = %.2f", r_val)))
      
      p <- ggplot(df_temp, aes(x = X, y = Y, color = as.factor(Group), group = as.factor(Group))) +
        geom_point(size = 2, alpha = 0.7) +
        geom_smooth(method = "lm", formula = form_plot, se = FALSE, linewidth = 1) +
        geom_text(data = labels_df, aes(x = x_pos, y = y_pos, label = label), vjust = -0.8, fontface = "bold", size = 4.5, show.legend = FALSE) +
        labs(x = input$r_xlab, y = input$r_ylab, title = "Regressão por Grupo", color = input$r_group) +
        theme_minimal()
        
      if(input$r_cor == "Preto e Branco") p <- p + scale_color_grey()
      
    } else {
      df_temp <- data.frame(X = x_val, Y = y_val) %>% na.omit()
      
      r_val <- tryCatch(cor(df_temp$X, df_temp$Y, method = "pearson"), error = function(e) NA)
      x_pos <- mean(df_temp$X, na.rm = TRUE)
      y_pos <- mean(df_temp$Y, na.rm = TRUE)
      
      form_lm <- if(input$grau_poly == 1) "Y ~ X" else "Y ~ poly(X, 2, raw=TRUE)"
      fit <- tryCatch(lm(as.formula(form_lm), data = df_temp), error = function(e) NULL)
      if (!is.null(fit)) {
        y_pos <- predict(fit, newdata = data.frame(X = x_pos))
      }
      
      labels_df <- data.frame(
        X = x_pos,
        Y = y_pos,
        label = ifelse(is.na(r_val), "", sprintf("r = %.2f", r_val))
      )
      
      cor_p <- if(input$r_cor == "Preto e Branco") "#333" else "#2c3e50"
      cor_l <- if(input$r_cor == "Preto e Branco") "#000" else "#e74c3c"
      
      p <- ggplot(df_temp, aes(x = X, y = Y)) +
        geom_point(size = 2, color = cor_p) +
        geom_smooth(method = "lm", formula = form_plot, color = cor_l, se = FALSE, linewidth = 1) +
        geom_text(data = labels_df, aes(x = X, y = Y, label = label), vjust = -0.8, fontface = "bold", size = 4.5, color = cor_l) +
        labs(x = input$r_xlab, y = input$r_ylab, title = "Ajuste de Regressão") +
        theme_minimal()
    }
    
    p <- aplicar_estilo_grafico(p, input$r_font_family, input$r_font_title, input$r_font_axes, input$r_font_legend, as.numeric(input$r_font_rot_x), input$r_show_title, input$r_show_legend)
    p
  })
  
  output$plot_regressao <- renderPlot({ plot_regressao_reactive() })
  exportPlotServer("export_regressao", plot_regressao_reactive, "regressao_grafico")
  
  # === SERVER: EPIDEMIOLOGIA (LONG FORMAT) ===
  observe({
    req(dataset_edited())
    df <- dataset_edited()
    updateSelectInput(session, "epi_y", choices = get_num_vars(df))
    updateSelectInput(session, "epi_time", choices = get_num_vars(df))
    updateSelectInput(session, "epi_id", choices = get_all_vars(df))
    updateSelectInput(session, "epi_group", choices = c("Nenhum", get_all_vars(df)))
  })
  
  dataset_aacpd <- reactiveVal(NULL)
  
  observeEvent(input$btn_calc_aacpd, {
    req(dataset_edited(), input$epi_y, input$epi_time, input$epi_id)
    df <- dataset_edited()
    
    if(input$epi_y == "" || input$epi_time == "" || input$epi_id == "") {
      showNotification("Selecione Y, Tempo e ID da Parcela para calcular.", type = "warning")
      return()
    }
    
    df[[input$epi_y]] <- as.numeric(as.character(df[[input$epi_y]]))
    df[[input$epi_time]] <- as.numeric(as.character(df[[input$epi_time]]))
    
    df_aacpd <- tryCatch({
      df %>%
        group_by(.data[[input$epi_id]], across(any_of(input$epi_group))) %>%
        arrange(.data[[input$epi_time]]) %>%
        summarise(
          AACPD = agricolae::audpc(.data[[input$epi_y]], .data[[input$epi_time]]),
          .groups = "drop"
        )
    }, error = function(e) {
      showNotification(paste("Erro ao calcular AACPD:", e$message), type = "error")
      NULL
    })
    
    if(!is.null(df_aacpd)) {
      dataset_aacpd(df_aacpd)
      showNotification("AACPD calculada com sucesso usando o pacote agricolae!", type = "message")
    }
  })
  
  output$epi_integrate_ui <- renderUI({
    req(dataset_aacpd())
    actionButton("btn_integrate_aacpd", "Usar AACPD nas próximas análises", class = "btn-success w-100", icon = icon("arrow-right"))
  })
  
  observeEvent(input$btn_integrate_aacpd, {
    req(dataset_aacpd())
    dataset_edited(dataset_aacpd())
    showNotification("Base atualizada! A variável AACPD agora é a sua 'Resposta (Num)' nas abas de ANOVA e Testes de Médias.", type = "message", duration = 8)
  })
  
  plot_epi_curves_reactive <- reactive({
    req(dataset_edited(), input$epi_y, input$epi_time, input$epi_id)
    df <- dataset_edited()
    df[[input$epi_y]] <- as.numeric(as.character(df[[input$epi_y]]))
    df[[input$epi_time]] <- as.numeric(as.character(df[[input$epi_time]]))
    
    y_var <- input$epi_y
    t_var <- input$epi_time
    id_var <- input$epi_id
    grp_var <- input$epi_group
    
    if (grp_var != "Nenhum") {
      df_sum <- df %>%
        group_by(.data[[grp_var]], .data[[t_var]]) %>%
        summarise(Mean_Sev = mean(.data[[y_var]], na.rm = TRUE),
                  SE_Sev = sd(.data[[y_var]], na.rm = TRUE) / sqrt(n()),
                  .groups = "drop")
      
      p <- ggplot(df_sum, aes(x = .data[[t_var]], y = Mean_Sev, color = as.factor(.data[[grp_var]]), group = .data[[grp_var]])) +
        geom_line(linewidth = 1) +
        geom_point(size = 3) +
        geom_errorbar(aes(ymin = Mean_Sev - SE_Sev, ymax = Mean_Sev + SE_Sev), width = 0.3) +
        labs(x = input$epi_xlab, y = input$epi_ylab, color = grp_var, title = "Curvas de Progresso da Doença (Média ± EP)") +
        theme_minimal()
      
      if(input$epi_cor == "Preto e Branco") p <- p + scale_color_grey()
      
    } else {
      p <- ggplot(df, aes(x = .data[[t_var]], y = .data[[y_var]], group = as.factor(.data[[id_var]]))) +
        geom_line(color = "grey", alpha = 0.5) +
        geom_point(color = "grey", alpha = 0.5) +
        stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", linewidth = 1.2) +
        stat_summary(aes(group = 1), fun = mean, geom = "point", color = "black", size = 3) +
        labs(x = input$epi_xlab, y = input$epi_ylab, title = "Curvas Individuais de Progresso da Doença") +
        theme_minimal()
    }
    
    p <- aplicar_estilo_grafico(p, input$epi_font_family, input$epi_font_title, input$epi_font_axes, input$epi_font_legend, as.numeric(input$epi_font_rot_x), input$epi_show_title, input$epi_show_legend)
    p
  })
  
  output$plot_epi_curves <- renderPlot({ plot_epi_curves_reactive() })
  exportPlotServer("export_epi", plot_epi_curves_reactive, "curvas_progresso")
  
  output$tabela_aacpd <- renderDT({
    req(dataset_aacpd())
    datatable(dataset_aacpd(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  export_table_server("epi_table", input, output, data_reactive = dataset_aacpd, filename_prefix = "dados_aacpd")
  
  # === SERVER: MODELOS MISTOS ===
  output$ui_mix_y <- renderUI({ selectInput("mix_y", "Resposta (Y):", choices = get_num_vars(dataset_edited())) })
  output$ui_mix_fixo <- renderUI({ selectInput("mix_fixo", "Efeito Fixo (X) - ex: trat:", choices = get_all_vars(dataset_edited())) })
  output$ui_mix_exp <- renderUI({ selectInput("mix_exp", "Experimento/Local:", choices = get_all_vars(dataset_edited())) })
  output$ui_mix_bloco <- renderUI({ selectInput("mix_bloco", "Bloco dentro do Experimento (Opcional):", choices = c("Nenhum", get_all_vars(dataset_edited()))) })
  
  modelo_misto <- reactive({
    req(dataset_edited(), input$mix_y, input$mix_fixo, input$mix_exp)
    df <- dataset_edited()
    df[[input$mix_y]] <- as.numeric(as.character(df[[input$mix_y]]))
    if(input$mix_bloco != "Nenhum") {
      form_str <- paste(input$mix_y, "~", input$mix_fixo, "+ (1 |", input$mix_exp, "/", input$mix_bloco, ")")
    } else {
      form_str <- paste(input$mix_y, "~", input$mix_fixo, "+ (1 |", input$mix_exp, ")")
    }
    lmer(as.formula(form_str), data = df)
  })
  
  output$mix_res <- renderPrint({ req(modelo_misto()); mod <- modelo_misto(); cat("--- RESUMO DO MODELO (lmer) ---\n"); print(summary(mod)); cat("\n\n--- ANÁLISE DE DEVIÂNCIA (Efeitos Fixos - Wald) ---\n"); print(car::Anova(mod)) })
  
  plot_mix_multi_reactive <- reactive({
    req(modelo_misto(), input$mix_fixo, input$mix_y, input$mix_exp)
    df <- dataset_edited()
    df[[input$mix_y]] <- as.numeric(as.character(df[[input$mix_y]]))
    mod <- modelo_misto()
    fixefs <- fixef(mod); int_geral <- fixefs[1]; slope_geral <- if(length(fixefs) > 1) fixefs[2] else 0
    
    if(is.numeric(df[[input$mix_fixo]])) {
      p <- ggplot(df, aes(x = .data[[input$mix_fixo]], y = .data[[input$mix_y]], group = as.factor(.data[[input$mix_exp]]))) + geom_point(color = "gray", alpha = 0.7) + geom_smooth(method = "lm", se = FALSE, color = "gray", linewidth = 0.5) + geom_abline(intercept = int_geral, slope = slope_geral, linewidth = 2, color = "black") + theme_classic() + labs(x = input$mix_xlab, y = input$mix_ylab, title = "LMM: Múltiplos Experimentos")
    } else {
      p <- ggplot(df, aes(x = as.factor(.data[[input$mix_fixo]]), y = .data[[input$mix_y]], fill = as.factor(.data[[input$mix_exp]]))) + geom_boxplot(alpha = 0.7) + theme_minimal() + labs(x = input$mix_xlab, y = input$mix_ylab, fill = "Experimento", title = "LMM: Efeitos por Experimento")
    }
    
    p <- aplicar_estilo_grafico(p, input$mix_font_family, input$mix_font_title, input$mix_font_axes, input$mix_font_legend, as.numeric(input$mix_font_rot_x), input$mix_show_title, input$mix_show_legend)
    p
  })
  
  output$plot_mix_multi <- renderPlot({ plot_mix_multi_reactive() })
  exportPlotServer("export_mix", plot_mix_multi_reactive, "lmm_grafico")
  
  output$plot_mix_residuos <- renderPlot({ req(modelo_misto()); mod <- modelo_misto(); sim_res <- simulateResiduals(fittedModel = mod); plot(sim_res) })
  
  # === SERVER: GLM ===
  output$ui_glm_y <- renderUI({ selectInput("glm_y", "Resposta (Y):", choices = get_num_vars(dataset_edited())) })
  output$ui_glm_x <- renderUI({ selectInput("glm_x", "Preditor (X):", choices = names(dataset_edited()), multiple = TRUE) })
  
  modelo_glm <- reactive({
    req(dataset_edited(), input$glm_y, input$glm_x, input$glm_family)
    df <- dataset_edited()
    df[[input$glm_y]] <- as.numeric(as.character(df[[input$glm_y]]))
    vars_x <- paste(input$glm_x, collapse = " + ")
    form <- as.formula(paste(input$glm_y, "~", vars_x))
    
    if (input$glm_family == "negbin") {
      MASS::glm.nb(form, data = df)
    } else {
      glm(form, family = input$glm_family, data = df)
    }
  })
  
  output$glm_res <- renderPrint({ req(modelo_glm()); summary(modelo_glm()) })
  output$plot_glm_diag <- renderPlot({ req(modelo_glm()); df_diag <- data.frame(Fitted = predict(modelo_glm(), type="response"), Residuals = residuals(modelo_glm(), type="deviance")); ggplot(df_diag, aes(x = Fitted, y = Residuals)) + geom_point(color="#2c3e50") + geom_hline(yintercept=0, color="#e74c3c", linetype="dashed") + geom_smooth(se=FALSE, color="#3498db", method="loess") + theme_minimal() + labs(title="GLM: Resíduos (Deviance) vs Ajustados") })
  
  # === SERVER: MULTIVARIADA (PCA) ===
  observe({
    req(dataset_edited())
    cols <- get_num_vars(dataset_edited())
    updateSelectInput(session, "pca_cols", choices = cols)
    updateSelectInput(session, "pca_color_var", choices = c("Nenhum", get_all_vars(dataset_edited())))
  })
  
  pca_data_aligned <- reactive({
    req(dataset_edited(), input$pca_cols)
    cols <- input$pca_cols
    if (length(cols) < 2) return(NULL)
    
    all_vars <- unique(c(cols, if (input$pca_color_var != "Nenhum") input$pca_color_var else NULL))
    df_sub <- dataset_edited() %>% dplyr::select(all_of(all_vars))
    for (col in cols) {
      df_sub[[col]] <- as.numeric(as.character(df_sub[[col]]))
    }
    df_clean <- na.omit(df_sub)
    return(df_clean)
  })
  
  pca_object <- reactive({
    df_clean <- pca_data_aligned()
    req(df_clean)
    cols <- input$pca_cols
    if (nrow(df_clean) < 3) return(NULL)
    prcomp(df_clean[, cols], center = input$pca_center, scale. = input$pca_scale)
  })
  
  output$pca_summary <- renderPrint({
    req(pca_object())
    summary(pca_object())
  })
  
  pca_loadings_reactive <- reactive({
    req(pca_object())
    rot <- pca_object()$rotation
    df_rot <- as.data.frame(rot)
    df_rot <- cbind(Variavel = rownames(df_rot), df_rot)
    rownames(df_rot) <- NULL
    df_rot
  })
  output$pca_loadings_table <- renderDT({ datatable(pca_loadings_reactive(), options = list(pageLength = 10, scrollX = TRUE)) })
  export_table_server("pca_table", input, output, data_reactive = pca_loadings_reactive, filename_prefix = "pca_loadings")
  
  plot_pca_scree_reactive <- reactive({
    req(pca_object())
    p <- factoextra::fviz_eig(pca_object(), addlabels = TRUE, barfill = "#2c3e50", barcolor = "#2c3e50") +
      theme_minimal() +
      labs(title = "Scree Plot - Variância Explicada", x = "Componentes Principais", y = "% de Variância")
    
    p <- aplicar_estilo_grafico(p, input$pca_font_family, input$pca_font_title, input$pca_font_axes, input$pca_font_legend, as.numeric(input$pca_font_rot_x), input$pca_show_title, input$pca_show_legend)
    p
  })
  output$plot_pca_scree <- renderPlot({ plot_pca_scree_reactive() })
  exportPlotServer("export_pca_scree", plot_pca_scree_reactive, "pca_variancia_scree")
  
  plot_pca_biplot_reactive <- reactive({
    req(pca_object(), pca_data_aligned())
    pca_res <- pca_object()
    df_clean <- pca_data_aligned()
    
    if (!is.null(input$pca_color_var) && input$pca_color_var != "Nenhum") {
      grp <- input$pca_color_var
      p <- factoextra::fviz_pca_biplot(
        pca_res,
        geom.ind = "point",
        col.ind = df_clean[[grp]],
        palette = "jco",
        addEllipses = TRUE,
        legend.title = grp,
        col.var = "#e74c3c",
        repel = TRUE
      ) +
        theme_minimal() +
        labs(title = "Biplot da PCA", x = "CP1", y = "CP2")
    } else {
      p <- factoextra::fviz_pca_biplot(
        pca_res,
        geom.ind = "point",
        col.ind = "#2c3e50",
        col.var = "#e74c3c",
        repel = TRUE
      ) +
        theme_minimal() +
        labs(title = "Biplot da PCA", x = "CP1", y = "CP2")
    }
    
    p <- aplicar_estilo_grafico(p, input$pca_font_family, input$pca_font_title, input$pca_font_axes, input$pca_font_legend, as.numeric(input$pca_font_rot_x), input$pca_show_title, input$pca_show_legend)
    p
  })
  output$plot_pca_biplot <- renderPlot({ plot_pca_biplot_reactive() })
  exportPlotServer("export_pca_biplot", plot_pca_biplot_reactive, "pca_biplot")
  
  # === SERVER: MAPA ESPACIAL ===
  output$tabela_spat_dados <- renderDT({
    req(dataset_edited(), input$spat_lat, input$spat_lon, input$spat_resp)
    df <- dataset_edited()
    df[[input$spat_lat]] <- as.numeric(as.character(df[[input$spat_lat]]))
    df[[input$spat_lon]] <- as.numeric(as.character(df[[input$spat_lon]]))
    df[[input$spat_resp]] <- as.numeric(as.character(df[[input$spat_resp]]))
    cols <- unique(c(input$spat_lat, input$spat_lon, input$spat_resp))
    df_sub <- df %>% dplyr::select(all_of(cols))
    datatable(df_sub, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$plot_spat_map <- renderLeaflet({
    req(dataset_edited(), input$spat_lat, input$spat_lon, input$spat_resp)
    df <- dataset_edited()
    df[[input$spat_lat]] <- as.numeric(as.character(df[[input$spat_lat]]))
    df[[input$spat_lon]] <- as.numeric(as.character(df[[input$spat_lon]]))
    df[[input$spat_resp]] <- as.numeric(as.character(df[[input$spat_resp]]))
    
    # Protegendo o select com dplyr::select contra conflito com MASS
    # Projetamos e renomeamos as colunas de interesse
    grp_col <- input$spat_group
    if (!is.null(grp_col) && grp_col != "Nenhum" && grp_col %in% colnames(df)) {
      df_map <- df %>%
        dplyr::select(
          lat = !!sym(input$spat_lat),
          lon = !!sym(input$spat_lon),
          value = !!sym(input$spat_resp),
          group = !!sym(grp_col)
        ) %>%
        dplyr::filter(!is.na(lat), !is.na(lon), !is.na(value))
    } else {
      df_map <- df %>%
        dplyr::select(
          lat = !!sym(input$spat_lat),
          lon = !!sym(input$spat_lon),
          value = !!sym(input$spat_resp)
        ) %>%
        dplyr::filter(!is.na(lat), !is.na(lon), !is.na(value))
    }
    
    # Inicialização do mapa
    lf <- leaflet(df_map) %>%
      addTiles()
    
    max_val <- max(df_map$value, na.rm = TRUE)
    if(is.na(max_val) || max_val == 0) max_val <- 1
    
    # Criamos paleta de cores contínua mapeada para a resposta (severidade/incidência)
    pal <- colorNumeric(palette = "viridis", domain = df_map$value)
    
    if (!is.null(grp_col) && grp_col != "Nenhum" && "group" %in% colnames(df_map)) {
      lf <- lf %>% addCircleMarkers(
        lng = ~lon,
        lat = ~lat,
        radius = ~ (value / max_val) * input$spat_radius_mult + 3,
        color = ~pal(value),
        stroke = FALSE,
        fillOpacity = 0.7,
        popup = ~paste0(
          "<b>Resposta (", input$spat_resp, "): </b>", value, "<br>",
          "<b>Grupo (", grp_col, "): </b>", group
        )
      ) %>%
      addLegend(
        pal = pal,
        values = ~value,
        title = input$spat_resp,
        position = "bottomright"
      )
    } else {
      lf <- lf %>% addCircleMarkers(
        lng = ~lon,
        lat = ~lat,
        radius = ~ (value / max_val) * input$spat_radius_mult + 3,
        color = ~pal(value),
        stroke = FALSE,
        fillOpacity = 0.7,
        popup = ~paste0("<b>Resposta (", input$spat_resp, "): </b>", value)
      ) %>%
      addLegend(
        pal = pal,
        values = ~value,
        title = input$spat_resp,
        position = "bottomright"
      )
    }
    
    lf
  })
  
  # === SERVER: DOSE-RESPOSTA ===
  modelo_drc <- reactive({
    req(
      dataset_edited(), 
      input$drc_y, 
      input$drc_x, 
      input$drc_y != "", 
      input$drc_x != ""
    )
    df <- dataset_edited()
    
    # 1. Converter para numérico com segurança
    y_vals <- as.numeric(as.character(df[[input$drc_y]]))
    x_vals <- as.numeric(as.character(df[[input$drc_x]]))
    
    # Se todos forem NA, ou se a conversão falhar totalmente
    if (all(is.na(x_vals)) || all(is.na(y_vals))) {
      showNotification("Erro ao ajustar o modelo: a coluna de Dose ou a de Resposta contém apenas valores inválidos ou NAs.", type = "error", duration = 8)
      return(NULL)
    }
    
    df_clean <- df
    df_clean[[input$drc_y]] <- y_vals
    df_clean[[input$drc_x]] <- x_vals
    
    # Remover NAs e Infinitos
    df_clean <- df_clean[!is.na(df_clean[[input$drc_x]]) & !is.na(df_clean[[input$drc_y]]), ]
    df_clean <- df_clean[is.finite(df_clean[[input$drc_x]]) & is.finite(df_clean[[input$drc_y]]), ]
    
    # 2. Validações preliminares matemáticas para evitar crash no C/Fortran
    if (nrow(df_clean) < 4) {
      showNotification("Erro ao ajustar o modelo: número insuficiente de pontos de dados válidos (mínimo 4).", type = "error", duration = 8)
      return(NULL)
    }
    
    # Modelos log-logísticos não aceitam doses negativas
    if (any(df_clean[[input$drc_x]] < 0)) {
      showNotification("Erro ao ajustar o modelo: a coluna de Dose contém valores negativos, o que não é suportado pelo modelo log-logístico.", type = "error", duration = 8)
      return(NULL)
    }
    
    # Se a resposta tiver variância zero (todos os valores iguais), o ajuste é singular
    if (var(df_clean[[input$drc_y]]) == 0) {
      showNotification("Erro ao ajustar o modelo: a variável Resposta tem variância zero (todos os valores são idênticos).", type = "error", duration = 8)
      return(NULL)
    }
    
    # Verificar número de níveis de dose únicos
    unique_doses <- unique(df_clean[[input$drc_x]])
    if (length(unique_doses) < 3) {
      showNotification("Erro ao ajustar o modelo: número de doses únicas insuficiente. É necessário pelo menos 3 doses diferentes.", type = "error", duration = 8)
      return(NULL)
    }
    
    # 3. Validação dos grupos (se houver agrupamento)
    has_group <- (input$drc_group != "Nenhum" && input$drc_group %in% colnames(df_clean))
    if (has_group) {
      grp_col <- input$drc_group
      df_clean[[grp_col]] <- as.factor(df_clean[[grp_col]])
      groups <- unique(df_clean[[grp_col]])
      n_groups <- length(groups)
      
      # Evitar super-parametrização
      req_total_points <- if (input$drc_model == "LL.4") (4 * n_groups) else (3 * n_groups)
      if (nrow(df_clean) < req_total_points) {
        showNotification(sprintf("Erro: Pontos insuficientes para o agrupamento. Necessita de pelo menos %d pontos no total para %d grupos.", req_total_points, n_groups), type = "error", duration = 8)
        return(NULL)
      }
      
      # Validar cada grupo individualmente
      for (g in groups) {
        sub_df <- df_clean[df_clean[[grp_col]] == g, ]
        req_sub_points <- if (input$drc_model == "LL.4") 4 else 3
        if (nrow(sub_df) < req_sub_points) {
          showNotification(sprintf("Erro: O grupo '%s' tem apenas %d pontos. O modelo exige pelo menos %d pontos por grupo.", as.character(g), nrow(sub_df), req_sub_points), type = "error", duration = 8)
          return(NULL)
        }
        if (length(unique(sub_df[[input$drc_x]])) < 3) {
          showNotification(sprintf("Erro: O grupo '%s' tem menos de 3 doses únicas.", as.character(g)), type = "error", duration = 8)
          return(NULL)
        }
        if (var(sub_df[[input$drc_y]]) == 0) {
          showNotification(sprintf("Erro: A resposta no grupo '%s' tem variância zero.", as.character(g)), type = "error", duration = 8)
          return(NULL)
        }
      }
    }
    
    # Determinar a função inicial a usar
    initial_fct <- if(input$drc_model == "LL.3") drc::LL.3() else drc::LL.4()
    
    # Função auxiliar para ajustar com segurança
    ajustar_drm <- function(fct_to_use) {
      if (has_group) {
        drc::drm(
          as.formula(paste(input$drc_y, "~", input$drc_x)), 
          curveid = as.formula(paste("~", input$drc_group)), 
          data = df_clean, 
          fct = fct_to_use
        )
      } else {
        drc::drm(
          as.formula(paste(input$drc_y, "~", input$drc_x)), 
          data = df_clean, 
          fct = fct_to_use
        )
      }
    }
    
    # TryCatch Definitivo e Fallback
    fit <- tryCatch({
      fit_obj <- ajustar_drm(initial_fct)
      # Validar se o objeto do modelo gerado possui covariância válida para evitar crashes no drc::ED ou predict
      cov_mat <- tryCatch({ vcov(fit_obj) }, error = function(e) NULL)
      if (is.null(cov_mat) || any(is.na(cov_mat)) || any(is.nan(cov_mat))) {
        stop("Modelo gerou matriz de covariância singular ou inválida.")
      }
      fit_obj
    }, error = function(e) {
      # Fallback: Se o modelo LL.4 falhar, tenta ajustar um modelo LL.3 (3 parâmetros) automaticamente antes de desistir.
      if (input$drc_model == "LL.4") {
        showNotification("O modelo LL.4 não convergiu. Tentando ajuste de fallback usando o modelo LL.3...", type = "warning", duration = 5)
        tryCatch({
          fit_obj_fallback <- ajustar_drm(drc::LL.3())
          cov_mat_fb <- tryCatch({ vcov(fit_obj_fallback) }, error = function(e) NULL)
          if (is.null(cov_mat_fb) || any(is.na(cov_mat_fb)) || any(is.nan(cov_mat_fb))) {
            stop("Modelo de fallback gerou matriz de covariância singular ou inválida.")
          }
          fit_obj_fallback
        }, error = function(e2) {
          showNotification("Erro ao ajustar o modelo: verifique se a coluna de Dose é numérica e se há pontos suficientes para o modelo LL.4", type = "error", duration = 8)
          NULL
        })
      } else {
        showNotification("Erro ao ajustar o modelo: verifique se a coluna de Dose é numérica e se há pontos suficientes para o modelo LL.4", type = "error", duration = 8)
        NULL
      }
    })
    
    fit
  })
  
  output$drc_summary <- renderPrint({
    validate(need(!is.null(modelo_drc()), "Aguardando ajuste do modelo..."))
    summary(modelo_drc())
  })
  
  drc_ec50_reactive <- reactive({
    mod <- modelo_drc()
    req(mod)
    
    # 1. Tentar calcular o EC50 com interval = 'delta'
    df_res <- tryCatch({
      res <- drc::ED(mod, 50, interval = "delta", display = FALSE)
      df_temp <- as.data.frame(res)
      df_temp <- cbind(Parametro = rownames(df_temp), df_temp)
      rownames(df_temp) <- NULL
      colnames(df_temp) <- c("Curva / Parâmetro", "EC50 Estimado", "Erro Padrão", "Limite Inferior (95%)", "Limite Superior (95%)")
      df_temp$Nota <- "Intervalo calculado (Delta)"
      df_temp
    }, error = function(e) {
      # 2. Se falhar, tentar calcular APENAS a estimativa (interval = 'none')
      tryCatch({
        res <- drc::ED(mod, 50, interval = "none", display = FALSE)
        df_temp <- as.data.frame(res)
        df_temp <- cbind(Parametro = rownames(df_temp), df_temp)
        rownames(df_temp) <- NULL
        # Como interval = 'none' só tem Estimate e Std. Error, criamos colunas NA para os limites
        df_temp$`Limite Inferior (95%)` <- NA_real_
        df_temp$`Limite Superior (95%)` <- NA_real_
        colnames(df_temp) <- c("Curva / Parâmetro", "EC50 Estimado", "Erro Padrão", "Limite Inferior (95%)", "Limite Superior (95%)")
        df_temp$Nota <- "Não foi possível estimar o intervalo de confiança"
        # Enviar aviso amigável
        showNotification("Aviso: Não foi possível estimar o intervalo de confiança para o EC50 (usando apenas a estimativa pontual).", type = "warning", duration = 8)
        df_temp
      }, error = function(e2) {
        NULL
      })
    })
    
    if (is.null(df_res)) {
      df_res <- data.frame(
        `Curva / Parâmetro` = "Geral",
        `EC50 Estimado` = NA_real_,
        `Erro Padrão` = NA_real_,
        `Limite Inferior (95%)` = NA_real_,
        `Limite Superior (95%)` = NA_real_,
        Nota = "Erro: Não foi possível estimar o EC50.",
        check.names = FALSE
      )
    }
    
    df_res
  })
  
  output$drc_ec50_table <- renderDT({
    validate(need(!is.null(modelo_drc()), "Aguardando ajuste do modelo..."))
    datatable(drc_ec50_reactive(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  export_table_server("drc_table", input, output, data_reactive = drc_ec50_reactive, filename_prefix = "ec50_resultados")
  
  plot_drc_reactive <- reactive({
    mod <- modelo_drc()
    req(mod, dataset_edited(), input$drc_x, input$drc_y)
    df <- dataset_edited()
    
    df_plot <- df %>%
      mutate(
        X = as.numeric(.data[[input$drc_x]]),
        Y = as.numeric(.data[[input$drc_y]])
      )
    
    x_min <- min(df_plot$X, na.rm = TRUE)
    x_max <- max(df_plot$X, na.rm = TRUE)
    
    if(x_min > 0) {
      x_seq <- exp(seq(log(x_min), log(x_max), length.out = 200))
    } else {
      x_seq <- seq(x_min, x_max, length.out = 200)
    }
    
    p <- ggplot(df_plot, aes(x = X, y = Y))
    
    if (input$drc_group != "Nenhum" && input$drc_group %in% names(df)) {
      df_plot$Group <- as.factor(df_plot[[input$drc_group]])
      p <- ggplot(df_plot, aes(x = X, y = Y, color = Group)) +
        geom_point(size = 2.5, alpha = 0.7)
      
      groups <- unique(df_plot$Group)
      curve_list <- lapply(groups, function(g) {
        pred_df <- data.frame(X = x_seq)
        colnames(pred_df) <- input$drc_x
        pred_df[[input$drc_group]] <- factor(g, levels = levels(df_plot$Group))
        pred_y <- tryCatch({ predict(mod, newdata = pred_df) }, error = function(e) rep(NA, length(x_seq)))
        data.frame(X = x_seq, Y = pred_y, Group = g)
      })
      curve_df <- do.call(rbind, curve_list)
      
      p <- p + geom_line(data = curve_df, aes(x = X, y = Y, color = Group), linewidth = 1)
    } else {
      p <- p + geom_point(size = 2.5, alpha = 0.7, color = "#2c3e50")
      
      pred_df <- data.frame(X = x_seq)
      colnames(pred_df) <- input$drc_x
      pred_y <- tryCatch({ predict(mod, newdata = pred_df) }, error = function(e) rep(NA, length(x_seq)))
      curve_df <- data.frame(X = x_seq, Y = pred_y)
      
      p <- p + geom_line(data = curve_df, aes(x = X, y = Y), color = "#e74c3c", linewidth = 1)
    }
    
    p <- p +
      labs(x = input$drc_xlab, y = input$drc_ylab, title = "Curva de Dose-Resposta", color = input$drc_group) +
      theme_minimal()
    
    if(x_min > 0) {
      p <- p + scale_x_log10()
    }
    
    p <- aplicar_estilo_grafico(p, input$drc_font_family, input$drc_font_title, input$drc_font_axes, input$drc_font_legend, as.numeric(input$drc_font_rot_x), input$drc_show_title, input$drc_show_legend)
    p
  })
  
  output$plot_drc <- renderPlot({
    validate(need(!is.null(modelo_drc()), "Aguardando ajuste do modelo..."))
    plot_drc_reactive()
  })
  exportPlotServer("export_drc", plot_drc_reactive, "dose_resposta_curva")
  
  # === SERVER: CONCORDÂNCIA ===
  ccc_calc_reactive <- reactive({
    req(dataset_edited(), input$ccc_x, input$ccc_y)
    df <- dataset_edited()
    x <- as.numeric(as.character(df[[input$ccc_x]]))
    y <- as.numeric(as.character(df[[input$ccc_y]]))
    calcular_ccc(x, y)
  })
  
  output$ccc_results <- renderPrint({
    res <- ccc_calc_reactive()
    req(res)
    cat("--- COEFICIENTE DE CORRELAÇÃO DE CONCORDÂNCIA DE LIN (CCC) ---\n\n")
    cat(sprintf("Número de observações (n): %d\n", res$n))
    cat(sprintf("Lin's CCC: %.4f\n", res$ccc))
    cat(sprintf("Pearson Correlation (r): %.4f\n", res$r))
    cat(sprintf("Bias Correction Factor (Cb): %.4f\n", res$c_b))
    cat("\n--- ESTATÍSTICAS DESCRITIVAS ---\n")
    cat(sprintf("Método 1 (%s): Média = %.4f | Desvio Padrão = %.4f\n", input$ccc_x, res$mean_x, res$sd_x))
    cat(sprintf("Método 2 (%s): Média = %.4f | Desvio Padrão = %.4f\n", input$ccc_y, res$mean_y, res$sd_y))
  })
  
  plot_ccc_scatter_reactive <- reactive({
    req(dataset_edited(), input$ccc_x, input$ccc_y)
    df <- dataset_edited()
    
    p <- ggplot(df, aes(x = as.numeric(as.character(.data[[input$ccc_x]])), y = as.numeric(as.character(.data[[input$ccc_y]])))) +
      geom_point(size = 2.5, alpha = 0.7, color = "#2c3e50") +
      geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red", linewidth = 1) +
      geom_smooth(method = "lm", formula = y ~ x, color = "#0d9488", se = FALSE, linewidth = 1) +
      labs(x = input$ccc_xlab, y = input$ccc_ylab, title = "Dispersão com Linha de Concordância Perfeita (y=x)") +
      theme_minimal()
      
    p <- aplicar_estilo_grafico(p, input$ccc_font_family, input$ccc_font_title, input$ccc_font_axes, input$ccc_font_legend, as.numeric(input$ccc_font_rot_x), input$ccc_show_title, input$ccc_show_legend)
    p
  })
  
  output$plot_ccc_scatter <- renderPlot({ plot_ccc_scatter_reactive() })
  exportPlotServer("export_ccc_scatter", plot_ccc_scatter_reactive, "concordancia_dispersao")
  
  plot_ccc_ba_reactive <- reactive({
    req(dataset_edited(), input$ccc_x, input$ccc_y)
    df <- dataset_edited()
    
    x <- as.numeric(as.character(df[[input$ccc_x]]))
    y <- as.numeric(as.character(df[[input$ccc_y]]))
    
    mean_val <- (x + y) / 2
    diff_val <- x - y
    
    df_ba <- data.frame(Mean = mean_val, Diff = diff_val)
    df_ba <- na.omit(df_ba)
    
    bias <- mean(df_ba$Diff)
    sd_diff <- sd(df_ba$Diff)
    ula <- bias + 1.96 * sd_diff
    lla <- bias - 1.96 * sd_diff
    
    p <- ggplot(df_ba, aes(x = Mean, y = Diff)) +
      geom_point(size = 2.5, alpha = 0.7, color = "#2c3e50") +
      geom_hline(yintercept = 0, linetype = "dotted", color = "black", linewidth = 0.8) +
      geom_hline(yintercept = bias, color = "#0d9488", linetype = "solid", linewidth = 1.2) +
      geom_hline(yintercept = ula, color = "#e11d48", linetype = "dashed", linewidth = 1) +
      geom_hline(yintercept = lla, color = "#e11d48", linetype = "dashed", linewidth = 1) +
      annotate("text", x = max(df_ba$Mean), y = bias, label = sprintf("Viés: %.3f", bias), vjust = -1, hjust = 1, color = "#0d9488", fontface = "bold") +
      annotate("text", x = max(df_ba$Mean), y = ula, label = sprintf("+1.96 DP: %.3f", ula), vjust = -1, hjust = 1, color = "#e11d48") +
      annotate("text", x = max(df_ba$Mean), y = lla, label = sprintf("-1.96 DP: %.3f", lla), vjust = 1.5, hjust = 1, color = "#e11d48") +
      labs(x = "Média dos Métodos", y = "Diferença (Método 1 - Método 2)", title = "Gráfico de Bland-Altman") +
      theme_minimal()
      
    p <- aplicar_estilo_grafico(p, input$ccc_font_family, input$ccc_font_title, input$ccc_font_axes, input$ccc_font_legend, as.numeric(input$ccc_font_rot_x), input$ccc_show_title, input$ccc_show_legend)
    p
  })
  
  output$plot_ccc_ba <- renderPlot({ plot_ccc_ba_reactive() })
  exportPlotServer("export_ccc_ba", plot_ccc_ba_reactive, "bland_altman_plot")
  
  # === SERVER: META-ANÁLISE ===
  modelo_meta <- reactive({
    req(dataset_edited(), input$meta_y, input$meta_treat, input$meta_study, input$meta_control, input$meta_active_treats)
    df <- dataset_edited()
    df[[input$meta_y]] <- as.numeric(as.character(df[[input$meta_y]]))
    
    df_clean <- na.omit(df[, c(input$meta_y, input$meta_treat, input$meta_study)])
    
    summary_df <- df_clean %>%
      group_by(.data[[input$meta_study]], .data[[input$meta_treat]]) %>%
      summarise(
        Mean = mean(.data[[input$meta_y]]),
        SD = sd(.data[[input$meta_y]]),
        N = n(),
        .groups = "drop"
      )
    
    grp_ctrl <- summary_df %>% dplyr::filter(.data[[input$meta_treat]] == input$meta_control)
    
    comparisons <- list()
    for (trt in input$meta_active_treats) {
      grp_trt <- summary_df %>% dplyr::filter(.data[[input$meta_treat]] == trt)
      merged_trt <- inner_join(grp_trt, grp_ctrl, by = input$meta_study, suffix = c("_trt", "_ctrl"))
      if (nrow(merged_trt) > 0) {
        merged_trt$active_treatment <- trt
        comparisons[[trt]] <- merged_trt
      }
    }
    
    if (length(comparisons) == 0) return(NULL)
    
    merged_meta <- do.call(rbind, comparisons)
    if (is.null(merged_meta) || nrow(merged_meta) < 2) return(NULL)
    
    merged_meta <- metafor::escalc(
      measure = "MD",
      m1i = Mean_trt, sd1i = SD_trt, n1i = N_trt,
      m2i = Mean_ctrl, sd2i = SD_ctrl, n2i = N_ctrl,
      data = merged_meta
    )
    
    merged_meta <- merged_meta %>%
      dplyr::filter(!is.na(yi) & !is.na(vi) & vi > 0)
    
    if (nrow(merged_meta) < 2) return(NULL)
    
    res <- tryCatch({
      metafor::rma(yi = yi, vi = vi, data = merged_meta, method = "REML")
    }, error = function(e) {
      NULL
    })
    
    list(model = res, data = merged_meta, control = input$meta_control, treatments = input$meta_active_treats)
  })
  
  output$meta_summary <- renderPrint({
    meta_res <- modelo_meta()
    if(is.null(meta_res)) return("Requer pelo menos 2 estudos/locais válidos com tratamentos correspondentes pós-escalc.")
    
    cat("--- MODELO DE META-ANÁLISE (Efeitos Aleatórios - REML) ---\n\n")
    if (is.null(meta_res$model)) {
      cat("Erro ao ajustar o modelo rma(). Verifique se há variabilidade suficiente.\n")
    } else {
      print(summary(meta_res$model))
    }
  })
  
  meta_table_reactive <- reactive({
    meta_res <- modelo_meta()
    req(meta_res)
    df_out <- meta_res$data %>%
      mutate(
        Diferenca = yi,
        Variancia = vi
      ) %>%
      dplyr::select(
        Study = !!sym(input$meta_study),
        active_treatment,
        Mean_trt, SD_trt, N_trt,
        Mean_ctrl, SD_ctrl, N_ctrl,
        Diferenca, Variancia
      )
      
    colnames(df_out) <- c(
      "Estudo / Local",
      "Tratamento Comparado",
      "Média Tratamento",
      "DP Tratamento",
      "N Tratamento",
      "Média Controle",
      "DP Controle",
      "N Controle",
      "Diferença (yi)",
      "Variância (vi)"
    )
    df_out
  })
  
  output$tabela_meta_estudos <- renderDT({
    req(meta_table_reactive())
    datatable(meta_table_reactive(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  export_table_server("meta_table", input, output, data_reactive = meta_table_reactive, filename_prefix = "meta_analise_estudos")
  
  plot_meta_forest_reactive <- reactive({
    meta_res <- modelo_meta()
    req(meta_res, meta_res$model)
    
    mod <- meta_res$model
    merged_meta <- meta_res$data
    
    forest_data <- data.frame(
      Study_Label = paste0(merged_meta[[input$meta_study]], " (", merged_meta$active_treatment, " vs ", meta_res$control, ")"),
      yi = merged_meta$yi,
      ci.lb = merged_meta$yi - 1.96 * sqrt(merged_meta$vi),
      ci.ub = merged_meta$yi + 1.96 * sqrt(merged_meta$vi),
      stringsAsFactors = FALSE
    )
    
    summary_est <- mod$beta[1, 1]
    summary_lb <- mod$ci.lb
    summary_ub <- mod$ci.ub
    
    summary_row <- data.frame(
      Study_Label = "Efeito Global",
      yi = summary_est,
      ci.lb = summary_lb,
      ci.ub = summary_ub,
      stringsAsFactors = FALSE
    )
    
    forest_data <- rbind(forest_data, summary_row)
    forest_data$Study_Label <- factor(forest_data$Study_Label, levels = rev(c(forest_data$Study_Label[forest_data$Study_Label != "Efeito Global"], "Efeito Global")))
    
    p <- ggplot(forest_data, aes(x = yi, y = Study_Label)) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
      geom_errorbarh(aes(xmin = ci.lb, xmax = ci.ub), height = 0.2, color = "#2c3e50", linewidth = 0.8) +
      geom_point(aes(shape = Study_Label, size = Study_Label, color = Study_Label)) +
      scale_shape_manual(values = c("Efeito Global" = 18, setNames(rep(15, nrow(merged_meta)), forest_data$Study_Label[forest_data$Study_Label != "Efeito Global"]))) +
      scale_size_manual(values = c("Efeito Global" = 5, setNames(rep(3, nrow(merged_meta)), forest_data$Study_Label[forest_data$Study_Label != "Efeito Global"]))) +
      scale_color_manual(values = c("Efeito Global" = "#e74c3c", setNames(rep("#2c3e50", nrow(merged_meta)), forest_data$Study_Label[forest_data$Study_Label != "Efeito Global"]))) +
      labs(x = input$meta_xlab, y = "Estudo / Comparação", title = "Forest Plot (Diferença de Médias)") +
      theme_minimal() +
      theme(legend.position = "none")
      
    p <- aplicar_estilo_grafico(p, input$meta_font_family, input$meta_font_title, input$meta_font_axes, input$meta_font_legend, 0, input$meta_show_title, FALSE)
    p
  })
  
  output$plot_meta_forest <- renderPlot({ plot_meta_forest_reactive() })
  exportPlotServer("export_meta_forest", plot_meta_forest_reactive, "meta_forest_plot")
  
}

shinyApp(ui, server)
