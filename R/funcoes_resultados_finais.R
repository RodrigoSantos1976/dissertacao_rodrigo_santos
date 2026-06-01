# OBJETIVO DESTE SCRIPT
# Este arquivo reúne a lógica operacional usada para reproduzir, na
# dissertação, as tabelas e figuras finais já aprovadas no projeto analítico.
# A ideia é deixar em um único lugar as rotinas repetitivas de leitura,
# cálculo, formatação e impressão, para que o arquivo `dissertacao.qmd`
# permaneça mais limpo e focado na apresentação dos resultados.
#
# O QUE ESTE ARQUIVO CONTÉM
# 1. Funções de leitura e preparação básica das bases finais.
# 2. Funções para calcular indicadores de desempenho e estatísticas
#    descritivas das carteiras e do mercado de referência.
# 3. Funções para estimar os modelos de apreçamento e montar a tabela
#    fundida com coeficientes, intervalos de confiança e diagnósticos.
# 4. Funções para desenhar o gráfico de retornos acumulados reais.
# 5. Funções auxiliares de formatação e impressão das tabelas em LaTeX.
#
# RESUMO DAS PRINCIPAIS FUNÇÕES
# - `ler_base_carteira()`: lê uma base final `.rds` e ordena os dados por data.
# - `calcular_tabela_desempenho_bruta()`: calcula Sharpe modificado, retorno
#   acumulado, retorno anualizado e número de observações.
# - `grafico_retorno_acumulado()`: monta o gráfico final com rótulos diretos.
# - `ajustar_modelos()`: estima CAPM, 3F, 4F e 5F.
# - `imprimir_tabela_modelos_fundidos_hc3()`: gera a tabela fundida dos
#   modelos com erros-padrão robustos HC3.
# - `imprimir_tabela_compacta_pdf()`: imprime as tabelas consolidadas em LaTeX.
# - `montar_tabela_desempenho_compacta()`: monta a tabela consolidada de
#   desempenho já pronta para impressão.
# - `montar_tabela_descritiva_compacta()`: monta a tabela consolidada de
#   estatísticas descritivas já pronta para impressão.

# Lê uma base final da dissertação e ordena as observações no tempo.
ler_base_carteira <- function(diretorio_bases, nome_arquivo) {
  # Lê o arquivo `.rds` indicado e garante que a série fique em ordem
  # cronológica antes de qualquer cálculo posterior.
  readr::read_rds(file.path(diretorio_bases, nome_arquivo)) %>%
    dplyr::arrange(date)
}

# Calcula os indicadores brutos de desempenho da carteira e da carteira de
# mercado (NEFIN) na mesma janela temporal.
calcular_tabela_desempenho_bruta <- function(dados_carteira) {
  # Converte os retornos em objetos `xts`, pois as funções de desempenho do
  # pacote PerformanceAnalytics trabalham melhor nesse formato temporal.
  retornos_carteira_xts <- xts::xts(
    x = as.matrix(dados_carteira$ret_carteira),
    order.by = dados_carteira$date
  )

  retornos_mercado_xts <- xts::xts(
    x = as.matrix(dados_carteira$rm_minus_rf + dados_carteira$risk_free),
    order.by = dados_carteira$date
  )

  risk_free_xts <- xts::xts(
    x = as.matrix(dados_carteira$risk_free),
    order.by = dados_carteira$date
  )

  # Calcula o índice de Sharpe modificado da carteira e do mercado de
  # referência usando a mesma taxa livre de risco observada na janela.
  indice_sharpe_modificado_carteira <- as.numeric(
    PerformanceAnalytics::SharpeRatio.modified(
      R = retornos_carteira_xts,
      Rf = risk_free_xts,
      p = 0.95,
      FUN = "VaR",
      annualize = TRUE
    )
  )

  indice_sharpe_modificado_mercado <- as.numeric(
    PerformanceAnalytics::SharpeRatio.modified(
      R = retornos_mercado_xts,
      Rf = risk_free_xts,
      p = 0.95,
      FUN = "VaR",
      annualize = TRUE
    )
  )

  # Calcula os retornos acumulados e anualizados das duas séries para compor a
  # tabela consolidada de desempenho.
  retorno_acumulado_carteira <- as.numeric(
    PerformanceAnalytics::Return.cumulative(retornos_carteira_xts)
  )

  retorno_acumulado_mercado <- as.numeric(
    PerformanceAnalytics::Return.cumulative(retornos_mercado_xts)
  )

  retorno_anualizado_carteira <- as.numeric(
    PerformanceAnalytics::Return.annualized(
      retornos_carteira_xts,
      scale = 12,
      geometric = TRUE
    )
  )

  retorno_anualizado_mercado <- as.numeric(
    PerformanceAnalytics::Return.annualized(
      retornos_mercado_xts,
      scale = 12,
      geometric = TRUE
    )
  )

  # Reúne todos os indicadores em uma tabela simples, com uma linha por medida
  # e uma coluna para a carteira e outra para o mercado de referência.
  tibble::tibble(
    Medida = c(
      "Índice de Sharpe modificado",
      "Retorno acumulado real",
      "Retorno anualizado real",
      "Número de observações"
    ),
    Carteira = c(
      indice_sharpe_modificado_carteira,
      retorno_acumulado_carteira,
      retorno_anualizado_carteira,
      nrow(dados_carteira)
    ),
    `Carteira de mercado (NEFIN)` = c(
      indice_sharpe_modificado_mercado,
      retorno_acumulado_mercado,
      retorno_anualizado_mercado,
      nrow(dados_carteira)
    )
  )
}

# Desenha o gráfico de retornos acumulados reais com rótulos diretos.
grafico_retorno_acumulado <- function(
  dados_carteira,
  fonte_artefatos,
  nudge_y_mercado_nefin = 0,
  expand_y_superior = 0.05
) {
  # Constrói uma base longa com os retornos acumulados da carteira e do
  # mercado. Esse formato facilita a montagem do gráfico com `ggplot2`.
  dados_grafico <- dados_carteira %>%
    dplyr::mutate(
      ret_carteira_mercado_nefin = rm_minus_rf + risk_free,
      retorno_acumulado_carteira = cumprod(1 + ret_carteira) - 1,
      retorno_acumulado_carteira_mercado_nefin =
        cumprod(1 + ret_carteira_mercado_nefin) - 1
    ) %>%
    dplyr::select(
      date,
      retorno_acumulado_carteira,
      retorno_acumulado_carteira_mercado_nefin
    ) %>%
    tidyr::pivot_longer(
      cols = c(
        retorno_acumulado_carteira,
        retorno_acumulado_carteira_mercado_nefin
      ),
      names_to = "serie",
      values_to = "retorno_acumulado"
    ) %>%
    dplyr::mutate(
      serie = dplyr::recode(
        serie,
        retorno_acumulado_carteira = "Carteira",
        retorno_acumulado_carteira_mercado_nefin =
          "Carteira de mercado (NEFIN)"
        )
      )

  # Identifica o ponto final de cada série para posicionar os rótulos diretos
  # no lado direito do gráfico.
  rotulos_grafico <- dados_grafico %>%
    dplyr::group_by(serie) %>%
    dplyr::slice_max(order_by = date, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(x_rotulo = date + 45)

  rotulo_carteira <- rotulos_grafico %>%
    dplyr::filter(serie == "Carteira")

  rotulo_mercado_nefin <- rotulos_grafico %>%
    dplyr::filter(serie == "Carteira de mercado (NEFIN)")

  # Desenha o gráfico final com duas linhas, sem legenda tradicional, e com
  # rótulos diretos para facilitar a leitura no PDF da dissertação.
  ggplot2::ggplot(
    dados_grafico,
    ggplot2::aes(
      x = date,
      y = retorno_acumulado,
      color = serie
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0,
      color = "grey70",
      linewidth = 0.4
    ) +
    ggplot2::geom_line(linewidth = 0.85) +
    ggrepel::geom_text_repel(
      data = rotulo_carteira,
      ggplot2::aes(
        x = x_rotulo,
        y = retorno_acumulado,
        label = serie
      ),
      direction = "y",
      hjust = 0,
      size = 3.6,
      box.padding = 0.25,
      point.padding = 0.2,
      min.segment.length = 0,
      segment.color = NA,
      seed = 123,
      show.legend = FALSE
    ) +
    ggrepel::geom_text_repel(
      data = rotulo_mercado_nefin,
      ggplot2::aes(
        x = x_rotulo,
        y = retorno_acumulado,
        label = serie
      ),
      nudge_y = nudge_y_mercado_nefin,
      direction = "y",
      hjust = 0,
      size = 3.6,
      box.padding = 0.25,
      point.padding = 0.2,
      min.segment.length = 0,
      segment.color = NA,
      seed = 123,
      show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "Carteira" = "#0072B2",
        "Carteira de mercado (NEFIN)" = "#D55E00"
      )
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0.02, expand_y_superior))
    ) +
    ggplot2::scale_x_date(
      date_breaks = "2 years",
      date_labels = "%Y",
      expand = ggplot2::expansion(mult = c(0.01, 0.18))
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Retorno acumulado",
      caption = fonte_artefatos
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      legend.position = "none",
      axis.title.y = ggplot2::element_text(size = 10),
      panel.grid.minor = ggplot2::element_blank(),
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 10,
        margin = ggplot2::margin(t = 8)
      ),
      plot.caption.position = "plot"
    )
}

# Estima os quatro modelos de apreçamento usados nas tabelas finais.
ajustar_modelos <- function(dados_carteira) {
  # Os modelos são estimados sobre o retorno excedente da carteira, isto é,
  # o retorno da carteira descontado da taxa livre de risco.
  dados_modelos <- dados_carteira %>%
    dplyr::mutate(ret_carteira_exced = ret_carteira - risk_free)

  # Retorna os quatro modelos na ordem em que eles aparecem na tabela fundida.
  list(
    "CAPM" = stats::lm(ret_carteira_exced ~ rm_minus_rf, data = dados_modelos),
    "3F (NEFIN)" = stats::lm(
      ret_carteira_exced ~ rm_minus_rf + smb + hml,
      data = dados_modelos
    ),
    "4F (NEFIN)" = stats::lm(
      ret_carteira_exced ~ rm_minus_rf + smb + hml + wml,
      data = dados_modelos
    ),
    "5F (NEFIN)" = stats::lm(
      ret_carteira_exced ~ rm_minus_rf + smb + hml + wml + iml,
      data = dados_modelos
    )
  )
}

# Traduz os nomes técnicos dos coeficientes para os rótulos exibidos ao leitor
# na tabela fundida dos modelos.
mapa_coeficientes <- c(
  "(Intercept)" = "Alfa",
  "rm_minus_rf" = "Beta",
  "smb" = "SMB",
  "hml" = "HML",
  "wml" = "WML",
  "iml" = "IML"
)

# Define a ordem, o rótulo e o formato numérico do bloco inferior da tabela
# fundida, que reúne ajuste do modelo e testes de diagnóstico.
mapa_ajuste_modelos_fundidos <- tibble::tribble(
  ~raw, ~clean, ~fmt,
  "nobs", "Observações", 0,
  "adj.r.squared", "R² ajustado", 3,
  "RESET", "RESET", 3,
  "White", "White", 3,
  "Breusch-Godfrey", "Breusch-Godfrey", 3,
  "Shapiro-Wilk", "Shapiro-Wilk", 3
)

# Calcula os valores-p dos testes de diagnóstico que entram na tabela fundida.
calcular_gof_diagnosticos_modelo <- function(model) {
  # Reúne, em um único objeto, os testes adicionais que serão mostrados abaixo
  # dos coeficientes estimados na tabela principal.
  data.frame(
    RESET = lmtest::resettest(model, type = "fitted")$p.value,
    White = whitestrap::white_test(model)$p_value,
    `Breusch-Godfrey` = lmtest::bgtest(model, order = 3)$p.value,
    `Shapiro-Wilk` = stats::shapiro.test(model$residuals)$p.value,
    check.names = FALSE
  )
}

# Aplica ajustes opcionais quando a tabela fundida exigir escala em LaTeX.
ajustar_escala_tabela_latex <- function(
  tabela,
  largura = 1,
  posicionamento = NULL,
  ambiente_tabela = FALSE,
  fonte_corpo = NULL,
  fonte_notas = NULL
) {
  # Se solicitado, ajusta o tamanho da fonte do corpo da tabela para ajudar no
  # encaixe em página ou em ambiente paisagem.
  if (!is.null(fonte_corpo)) {
    tabela <- tinytable::style_tt(
      x = tabela,
      i = 0:nrow(tabela),
      j = 1:ncol(tabela),
      fontsize = fonte_corpo
    )
  }

  # Se solicitado, ajusta separadamente o tamanho da fonte das notas.
  if (!is.null(fonte_notas)) {
    tabela <- tinytable::style_tt(
      x = tabela,
      i = "notes",
      fontsize = fonte_notas
    )
  }

  # Aplica o tema LaTeX da `tinytable`, inclusive a largura máxima permitida
  # para a tabela dentro do documento final.
  tinytable::theme_latex(
    x = tabela,
    resize_width = largura,
    resize_direction = "down",
    placement = posicionamento,
    environment_table = ambiente_tabela
  )
}

# Imprime a tabela fundida com ICs robustos HC3 e bloco final de diagnóstico.
imprimir_tabela_modelos_fundidos_hc3 <- function(
  lista_modelos,
  notas = NULL,
  largura = NULL,
  fonte_corpo = NULL,
  fonte_notas = NULL
) {
  # Monta a tabela fundida com coeficientes, intervalos de confiança robustos,
  # estatísticas de ajuste e testes de diagnóstico.
  tabela_modelos <- modelsummary::modelsummary(
    models = lista_modelos,
    estimate = "{estimate}",
    statistic = "[{conf.low}, {conf.high}]",
    vcov = "HC3",
    coef_map = mapa_coeficientes,
    gof_map = mapa_ajuste_modelos_fundidos,
    gof_function = calcular_gof_diagnosticos_modelo,
    conf_level = 0.95,
    fmt = 3,
    stars = FALSE,
    notes = notas,
    output = "tinytable"
  )

  # Aplica ajustes opcionais de largura e fonte apenas quando isso for pedido
  # explicitamente no chunk que imprime a tabela.
  if (!is.null(largura) || !is.null(fonte_corpo) || !is.null(fonte_notas)) {
    tabela_modelos <- ajustar_escala_tabela_latex(
      tabela = tabela_modelos,
      largura = if (is.null(largura)) 1 else largura,
      fonte_corpo = fonte_corpo,
      fonte_notas = fonte_notas
    )
  }

  tabela_modelos
}

# Escapa percentuais quando a tabela compacta é impressa em LaTeX.
escapar_percentuais_latex <- function(x) {
  gsub("%", paste0(intToUtf8(92), "%"), x, fixed = TRUE)
}

# Imprime uma tabela compacta em LaTeX com escala automática e notas no rodapé.
imprimir_tabela_compacta_pdf <- function(
  dados_tabela,
  titulo = NULL,
  notas,
  tamanho_fonte = 11,
  usar_caption_kable = TRUE
) {
  # Define o alinhamento das colunas e permite desligar a `caption` interna
  # quando a legenda já for controlada pelo próprio Quarto.
  alinhamento <- c("l", rep("c", ncol(dados_tabela) - 1))
  caption_tabela <- if (isTRUE(usar_caption_kable)) titulo else NULL

  # Imprime a tabela em LaTeX com escala automática e notas no rodapé, que é o
  # formato usado nas tabelas consolidadas do relatório final.
  kableExtra::kbl(
    x = as.data.frame(dados_tabela),
    format = "latex",
    booktabs = TRUE,
    escape = FALSE,
    align = alinhamento,
    caption = caption_tabela,
    linesep = ""
  ) %>%
    kableExtra::kable_styling(
      latex_options = c("scale_down", "HOLD_position"),
      font_size = tamanho_fonte,
      position = "center"
    ) %>%
    kableExtra::footnote(
      general = notas,
      general_title = "",
      threeparttable = TRUE,
      escape = FALSE,
      fixed_small_size = TRUE
    )
}

# Calcula a assimetria amostral com correção para amostras finitas.
calcular_assimetria_amostral <- function(retornos) {
  # Calcula os elementos básicos necessários para a fórmula corrigida.
  n <- length(retornos)
  media <- mean(retornos)
  desvio_padrao <- stats::sd(retornos)

  # Evita divisões inválidas quando a amostra é muito pequena ou sem variação.
  if (is.na(desvio_padrao) || desvio_padrao == 0 || n < 3) {
    return(NA_real_)
  }

  # Aplica a fórmula corrigida de assimetria amostral.
  n / ((n - 1) * (n - 2)) * sum(((retornos - media) / desvio_padrao)^3)
}

# Calcula a curtose amostral com correção para amostras finitas.
calcular_curtose_amostral <- function(retornos) {
  # Calcula os elementos básicos necessários para a fórmula corrigida.
  n <- length(retornos)
  media <- mean(retornos)
  desvio_padrao <- stats::sd(retornos)

  # Evita divisões inválidas quando a amostra é muito pequena ou sem variação.
  if (is.na(desvio_padrao) || desvio_padrao == 0 || n < 4) {
    return(NA_real_)
  }

  # Primeiro calcula o excesso de curtose corrigido para amostras finitas.
  excesso_curtose <- {
    termo_quarto_momento <- (n * (n + 1)) / ((n - 1) * (n - 2) * (n - 3))
    ajuste_normal <- 3 * (n - 1)^2 / ((n - 2) * (n - 3))

    termo_quarto_momento * sum(((retornos - media) / desvio_padrao)^4) -
      ajuste_normal
  }

  # Soma 3 ao excesso de curtose para obter a curtose total reportada na tabela.
  excesso_curtose + 3
}

# Calcula as estatísticas descritivas usadas na tabela consolidada.
calcular_estatisticas_descritivas_brutas <- function(retornos) {
  # Reúne, em uma única linha, as medidas descritivas da série de retornos.
  tibble::tibble(
    N = length(retornos),
    `Média mensal` = mean(retornos),
    `DP mensal` = stats::sd(retornos),
    Assimetria = calcular_assimetria_amostral(retornos),
    Curtose = calcular_curtose_amostral(retornos),
    `Mínimo mensal` = min(retornos),
    `Máximo mensal` = max(retornos)
  )
}

# Monta a tabela consolidada de desempenho das quatro carteiras.
montar_tabela_desempenho_consolidada <- function(lista_carteiras) {
  # Calcula os indicadores de cada carteira e do mercado correspondente e
  # empilha tudo em uma única tabela consolidada.
  dplyr::bind_rows(
    lapply(lista_carteiras, function(item_carteira) {
      calcular_tabela_desempenho_bruta(item_carteira$dados) %>%
        tidyr::pivot_longer(
          cols = c(Carteira, `Carteira de mercado (NEFIN)`),
          names_to = "Série",
          values_to = "Valor"
        ) %>%
        tidyr::pivot_wider(
          names_from = Medida,
          values_from = Valor
        ) %>%
        dplyr::mutate(
          Janela = item_carteira$janela,
          Série = dplyr::if_else(
            Série == "Carteira",
            item_carteira$serie_carteira,
            "Carteira de mercado (NEFIN)"
          ),
          .before = 1
        )
    })
  ) %>%
    # Impõe a ordem final das janelas e das séries para que a tabela fique
    # organizada exatamente como será mostrada ao leitor.
    dplyr::mutate(
      Janela = factor(
        Janela,
        levels = vapply(lista_carteiras, `[[`, character(1), "janela")
      ),
      Série = factor(
        Série,
        levels = c(
          "Carteira formada em março de 2015",
          "Carteira formada em março de 2015 (subperíodo)",
          "Carteira formada em março de 2020",
          "Carteira com recomposição anual",
          "Carteira de mercado (NEFIN)"
        )
      )
    ) %>%
    dplyr::arrange(Janela, Série) %>%
    dplyr::mutate(
      Janela = as.character(Janela),
      Série = as.character(Série)
    ) %>%
    # Renomeia as colunas para as abreviações usadas na versão final.
    dplyr::rename(
      `Sharpe mod.` = `Índice de Sharpe modificado`,
      `Retorno acum.` = `Retorno acumulado real`,
      `Retorno anual.` = `Retorno anualizado real`,
      `N` = `Número de observações`
    )
}

# Formata os valores da tabela consolidada de desempenho.
formatar_valor_desempenho_consolidado <- function(indicador, valor) {
  # Aplica um formato diferente para cada indicador: número simples, percentual
  # ou contagem inteira.
  dplyr::case_when(
    indicador == "Sharpe mod." ~ scales::number(valor, accuracy = 0.01),
    indicador %in% c("Retorno acum.", "Retorno anual.") ~
      scales::percent(valor, accuracy = 0.01),
    indicador == "N" ~ format(valor, big.mark = ".", scientific = FALSE),
    TRUE ~ as.character(valor)
  )
}

# Monta a versão compacta da tabela consolidada de desempenho.
montar_tabela_desempenho_compacta <- function(lista_carteiras) {
  montar_tabela_desempenho_consolidada(lista_carteiras) %>%
    # Remove a repetição desnecessária do mercado na janela da carteira com
    # recomposição anual e cria os rótulos curtos das colunas.
    dplyr::filter(
      !(
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "abril/2015 - novembro/2025"
      )
    ) %>%
    dplyr::mutate(
      Coluna = dplyr::case_when(
        Série == "Carteira formada em março de 2015" &
          Janela == "março/2015 - novembro/2025" ~ "$C_A$",
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "março/2015 - novembro/2025" ~ "$M_A$",
        Série == "Carteira formada em março de 2015 (subperíodo)" &
          Janela == "março/2015 - março/2020" ~ "$C_B$",
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "março/2015 - março/2020" ~ "$M_B$",
        Série == "Carteira formada em março de 2020" &
          Janela == "março/2020 - novembro/2025" ~ "$C_C$",
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "março/2020 - novembro/2025" ~ "$M_C$",
        Série == "Carteira com recomposição anual" &
          Janela == "abril/2015 - novembro/2025" ~ "$C_D$",
        TRUE ~ NA_character_
      )
    ) %>%
    # Reorganiza a tabela para o formato final: indicadores nas linhas e
    # carteiras/mercado nas colunas.
    dplyr::select(
      Coluna,
      `Sharpe mod.`,
      `Retorno acum.`,
      `Retorno anual.`,
      N
    ) %>%
    tidyr::pivot_longer(
      cols = -Coluna,
      names_to = "Indicador",
      values_to = "Valor"
    ) %>%
    dplyr::mutate(
      Indicador = factor(
        Indicador,
        levels = c("Sharpe mod.", "Retorno acum.", "Retorno anual.", "N")
      ),
      Coluna = factor(
        Coluna,
        levels = c("$C_A$", "$M_A$", "$C_B$", "$M_B$", "$C_C$", "$M_C$", "$C_D$")
      )
    ) %>%
    dplyr::arrange(Indicador, Coluna) %>%
    tidyr::pivot_wider(
      names_from = Coluna,
      values_from = Valor
    ) %>%
    # Formata os valores e escapa os símbolos de porcentagem para impressão em
    # LaTeX.
    dplyr::mutate(Indicador = as.character(Indicador)) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      dplyr::across(
        -Indicador,
        ~ formatar_valor_desempenho_consolidado(Indicador, .x)
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      dplyr::across(
        where(is.character),
        escapar_percentuais_latex
      )
    )
}

# Monta a tabela consolidada de estatísticas descritivas.
montar_tabela_descritiva_consolidada <- function(lista_carteiras) {
  # Primeiro separa as séries das próprias carteiras.
  series_carteiras <- dplyr::bind_rows(
    lapply(lista_carteiras, function(item_carteira) {
      tibble::tibble(
        Janela = item_carteira$janela,
        Série = item_carteira$serie_carteira,
        retornos = list(item_carteira$dados$ret_carteira)
      )
    })
  )

  # Depois constrói as séries equivalentes da carteira de mercado (NEFIN) nas
  # mesmas janelas temporais.
  series_mercado <- dplyr::bind_rows(
    lapply(lista_carteiras, function(item_carteira) {
      tibble::tibble(
        Janela = item_carteira$janela,
        Série = "Carteira de mercado (NEFIN)",
        retornos = list(
          item_carteira$dados$rm_minus_rf + item_carteira$dados$risk_free
        )
      )
    })
  ) %>%
    dplyr::distinct(Janela, Série, .keep_all = TRUE)

  # Junta carteiras e mercado, calcula as estatísticas de cada série e organiza
  # a tabela na ordem final de apresentação.
  dplyr::bind_rows(series_carteiras, series_mercado) %>%
    dplyr::mutate(
      Janela = factor(
        Janela,
        levels = unique(vapply(lista_carteiras, `[[`, character(1), "janela"))
      ),
      Série = factor(
        Série,
        levels = c(
          "Carteira formada em março de 2015",
          "Carteira formada em março de 2015 (subperíodo)",
          "Carteira formada em março de 2020",
          "Carteira com recomposição anual",
          "Carteira de mercado (NEFIN)"
        )
      )
    ) %>%
    dplyr::arrange(Janela, Série) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      estatisticas = list(calcular_estatisticas_descritivas_brutas(retornos))
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest_wider(estatisticas) %>%
    dplyr::mutate(
      Janela = as.character(Janela),
      Série = as.character(Série)
    ) %>%
    dplyr::select(
      Janela,
      Série,
      N,
      `Média mensal`,
      `DP mensal`,
      Assimetria,
      Curtose,
      `Mínimo mensal`,
      `Máximo mensal`
    )
}

# Formata os valores da tabela consolidada de estatísticas descritivas.
formatar_valor_descritivo_consolidado <- function(medida, valor) {
  # Percentuais são usados para média, desvio-padrão, mínimo e máximo; números
  # simples são usados para assimetria e curtose.
  dplyr::case_when(
    medida %in% c("Média", "Desvio-padrão", "Mínimo", "Máximo") ~
      scales::percent(valor, accuracy = 0.01),
    medida %in% c("Assimetria", "Curtose") ~
      scales::number(valor, accuracy = 0.01),
    TRUE ~ as.character(valor)
  )
}

# Monta a versão compacta da tabela consolidada de estatísticas descritivas.
montar_tabela_descritiva_compacta <- function(lista_carteiras) {
  montar_tabela_descritiva_consolidada(lista_carteiras) %>%
    # Remove a repetição desnecessária do mercado na janela da carteira com
    # recomposição anual e cria os rótulos curtos das colunas.
    dplyr::filter(
      !(
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "abril/2015 - novembro/2025"
      )
    ) %>%
    dplyr::mutate(
      Coluna = dplyr::case_when(
        Série == "Carteira formada em março de 2015" &
          Janela == "março/2015 - novembro/2025" ~ "$C_A$",
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "março/2015 - novembro/2025" ~ "$M_A$",
        Série == "Carteira formada em março de 2015 (subperíodo)" &
          Janela == "março/2015 - março/2020" ~ "$C_B$",
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "março/2015 - março/2020" ~ "$M_B$",
        Série == "Carteira formada em março de 2020" &
          Janela == "março/2020 - novembro/2025" ~ "$C_C$",
        Série == "Carteira de mercado (NEFIN)" &
          Janela == "março/2020 - novembro/2025" ~ "$M_C$",
        Série == "Carteira com recomposição anual" &
          Janela == "abril/2015 - novembro/2025" ~ "$C_D$",
        TRUE ~ NA_character_
      )
    ) %>%
    # Reorganiza a tabela para o formato final: medidas nas linhas e
    # carteiras/mercado nas colunas.
    dplyr::select(
      Coluna,
      `Média mensal`,
      `DP mensal`,
      Assimetria,
      Curtose,
      `Mínimo mensal`,
      `Máximo mensal`
    ) %>%
    tidyr::pivot_longer(
      cols = -Coluna,
      names_to = "Medida",
      values_to = "Valor"
    ) %>%
    dplyr::mutate(
      Medida = factor(
        Medida,
        levels = c(
          "Média mensal",
          "DP mensal",
          "Assimetria",
          "Curtose",
          "Mínimo mensal",
          "Máximo mensal"
        )
      ),
      Coluna = factor(
        Coluna,
        levels = c("$C_A$", "$M_A$", "$C_B$", "$M_B$", "$C_C$", "$M_C$", "$C_D$")
      )
    ) %>%
    dplyr::arrange(Medida, Coluna) %>%
    tidyr::pivot_wider(
      names_from = Coluna,
      values_from = Valor
    ) %>%
    # Converte os nomes longos das medidas em rótulos mais curtos, formata os
    # valores e escapa percentuais para a saída em LaTeX.
    dplyr::rowwise() %>%
    dplyr::mutate(
      Medida = dplyr::recode(
        as.character(Medida),
        `Média mensal` = "Média",
        `DP mensal` = "Desvio-padrão",
        `Mínimo mensal` = "Mínimo",
        `Máximo mensal` = "Máximo"
      ),
      dplyr::across(
        -Medida,
        ~ formatar_valor_descritivo_consolidado(Medida, .x)
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      dplyr::across(
        where(is.character),
        escapar_percentuais_latex
      )
    )
}
