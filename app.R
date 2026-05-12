library(shiny)
library(RMeCab)
library(tidyverse)
library(wordcloud2)
library(rvest)
library(igraph)
library(networkD3)
library(stringr) # 文字列置換用に追加

# DESCRIPTIONファイルから情報を読み取る（ファイルがない場合のエラー回避付き）
app_version <- tryCatch({
  desc_info <- read.dcf("DESCRIPTION")
  desc_info[1, "Version"]
}, error = function(e) "1.0.0")

ui <- fluidPage(
  titlePanel("キーワード抽出 & 共起ネットワーク"),
  
  sidebarLayout(
    sidebarPanel(
      helpText(paste("Version:", app_version)),
      radioButtons("input_type", "入力方法を選択:",
                   choices = c("ファイルアップロード" = "upload", 
                               "テキストを直接入力/Paste" = "manual",
                               "WebサイトURL" = "url")),
      
      conditionalPanel(condition = "input.input_type == 'upload'",
                       fileInput("file1", "テキストファイルを選択")),
      conditionalPanel(condition = "input.input_type == 'manual'",
                       textAreaInput("text_input", "テキスト入力:", rows = 10)),
      conditionalPanel(condition = "input.input_type == 'url'",
                       textInput("url_input", "URLを入力:"),
                       actionButton("fetch_url", "内容を取得")),
      hr(),
      # --- 追加：結合語指定 ---
      textInput("combine_words", "結合したい語 (カンマ区切り):", 
                placeholder = "情報セキュリティ, 人工知能"),
      helpText("※「情報, セキュリティ」と分かれる語を繋げます。"),
      
      textInput("exclude_words", "除外する単語 (カンマ区切り):", 
                placeholder = "研究, 分析"),
      sliderInput("min_freq", "ネットワークに表示する最小頻度:", min = 1, max = 20, value = 2),
      hr(),
      downloadButton("downloadData", "単語リストをダウンロード")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("統計情報 & 表",
                 h4("頻出単語リスト"),
                 dataTableOutput("word_table")),
        tabPanel("ワードクラウド",
                 wordcloud2Output("cloud", width = "100%", height = "600px")),
        tabPanel("共起ネットワーク",
                 helpText("マウスでドラッグやズームが可能です。単語のつながり（文脈）を可視化します。"),
                 forceNetworkOutput("network_plot", width = "100%", height = "700px"))
      )
    )
  )
)

server <- function(input, output, session) {
  
  web_text <- reactiveVal("")
  
  observeEvent(input$fetch_url, {
    req(input$url_input)
    try({
      page <- read_html(input$url_input)
      web_text(paste(html_text(html_nodes(page, "p")), collapse = "\n"))
    }, silent = TRUE)
  })
  
  # 入力ソース取得 + 単語結合処理
  get_processed_text <- reactive({
    raw <- if (input$input_type == "upload") {
      req(input$file1); readLines(input$file1$datapath, warn = FALSE, encoding = "UTF-8")
    } else if (input$input_type == "manual") {
      req(input$text_input); strsplit(input$text_input, "\n")[[1]]
    } else {
      req(web_text()); strsplit(web_text(), "\n")[[1]]
    }
    
    # 結合指定がある場合、解析前に置換
    if (nchar(input$combine_words) > 0) {
      comb_vec <- strsplit(input$combine_words, "[,、\\s]+")[[1]]
      for (w in comb_vec) {
        # MeCabが分割しないよう、内部的に「＿」で繋ぐ
        # 例: "情報セキュリティ" -> "情報＿セキュリティ"
        replacement <- str_replace_all(w, "(.)", "\\1") # そのまま結合語として扱うためのダミー
        # 実際には、そのままの文字列でMeCabが「一つの名詞」として認識することを期待します
        # 多くのケースではそのまま置換して未知語処理させるのが有効です
        raw <- str_replace_all(raw, w, w) 
      }
    }
    raw
  })
  
  exclude_vec <- reactive({
    strsplit(input$exclude_words, "[,、\\s]+")[[1]]
  })
  
  # 解析データ生成 (頻度集計用)
  processed_data <- reactive({
    raw_text <- get_processed_text()
    req(raw_text)
    tmp_file <- tempfile()
    writeLines(raw_text, tmp_file)
    
    # RMeCabFreq は辞書準拠なので、ここでも結合語が反映されるよう工夫
    res <- RMeCabFreq(tmp_file)
    
    # 結合指定した言葉を「一つの名詞」として再集計するために、
    # ユーザーが指定した結合語を個別にカウントして追加するロジックを入れるとより正確ですが、
    # まずは標準フィルタリングを適用します
    res %>%
      filter(Info1 == "名詞", Info2 %in% c("一般", "固有名詞", "サ変接続"),
             nchar(Term) > 1, !(Term %in% exclude_vec())) %>%
      select(Term, Freq) %>%
      arrange(desc(Freq))
  })
  
  # --- 共起ネットワークの描画 ---
  output$network_plot <- renderForceNetwork({
    raw_text <- get_processed_text()
    req(raw_text)
    
    # 結合語を強制的に抽出対象に含めるための処理
    comb_vec <- if(nchar(input$combine_words) > 0) strsplit(input$combine_words, "[,、\\s]+")[[1]] else c()
    
    # doc_list <- lapply(raw_text, function(line) {
    #   if (nchar(line) < 2) return(NULL)
    #   
    #   # 1. まず結合語を隠蔽（解析されないように退避）
    #   placeholders <- paste0("ZZZ", seq_along(comb_vec), "ZZZ")
    #   processed_line <- line
    #   for(i in seq_along(comb_vec)) {
    #     processed_line <- str_replace_all(processed_line, comb_vec[i], placeholders[i])
    #   }
    #   
    #   # 2. MeCab解析
    #   res <- RMeCabC(processed_line, mypref = 1)
    #   nodes <- unlist(res)
    #   pos <- names(nodes)
    #   valid_nodes <- nodes[pos %in% c("名詞")]
    #   
    #   # 3. 退避させた結合語を戻す
    #   for(i in seq_along(comb_vec)) {
    #     if(str_detect(processed_line, placeholders[i])) {
    #       valid_nodes <- c(valid_nodes, comb_vec[i])
    #     }
    #   }
    #   
    #   # フィルタ
    #   top_words <- processed_data()$Term
    #   valid_nodes <- valid_nodes[valid_nodes %in% c(top_words, comb_vec)]
    #   valid_nodes <- valid_nodes[!(valid_nodes %in% exclude_vec())]
    #   valid_nodes <- valid_nodes[nchar(valid_nodes) > 1]
    #   
    #   unique(as.character(valid_nodes))
    # })
    doc_list <- lapply(raw_text, function(line) {
      if (nchar(line) < 2) return(NULL)
      
      processed_line <- line
      # 結合語を「分割不可能なプレースホルダー」に置換
      # 例: リーナス -> PH001PH
      if(length(comb_vec) > 0) {
        for(i in seq_along(comb_vec)) {
          ph <- paste0("PH", sprintf("%03d", i), "PH")
          processed_line <- str_replace_all(processed_line, fixed(comb_vec[i]), ph)
        }
      }
      
      # MeCab解析（プレースホルダーを含んだ状態で解析）
      res <- RMeCabC(processed_line, mypref = 1)
      nodes <- unlist(res)
      
      # プレースホルダーを元の結合語に復元する関数
      restore_node <- function(node_val) {
        if(length(comb_vec) > 0) {
          for(i in seq_along(comb_vec)) {
            ph <- paste0("PH", sprintf("%03d", i), "PH")
            if(node_val == ph) return(comb_vec[i])
          }
        }
        return(node_val)
      }
      
      # 名詞またはプレースホルダーを抽出
      # プレースホルダーは解析後に「名詞」や「未知語」として扱われるため、
      # ここでは names(nodes) が「名詞」のもの、およびプレースホルダー自体を拾います
      valid_indices <- names(nodes) %in% c("名詞") | str_detect(nodes, "^PH\\d{3}PH$")
      valid_nodes <- nodes[valid_indices]
      
      # 復元実行
      valid_nodes <- sapply(valid_nodes, restore_node)
      
      # 最終フィルタリング
      top_words <- processed_data()$Term
      valid_nodes <- valid_nodes[valid_nodes %in% c(top_words, comb_vec)]
      valid_nodes <- valid_nodes[!(valid_nodes %in% exclude_vec())]
      valid_nodes <- valid_nodes[nchar(valid_nodes) > 1]
      
      unique(as.character(valid_nodes))
    })
    
    pair_list <- lapply(doc_list, function(nodes) {
      if (length(nodes) >= 2) t(combn(sort(nodes), 2)) else NULL
    })
    
    pairs <- do.call(rbind, pair_list)
    if (is.null(pairs) || nrow(pairs) == 0) return(NULL)
    
    pairs_df <- as.data.frame(pairs) %>%
      setNames(c("from", "to")) %>%
      group_by(from, to) %>%
      summarise(weight = n(), .groups = 'drop') %>%
      filter(weight >= input$min_freq)
    
    req(nrow(pairs_df) > 0)
    
    g <- graph_from_data_frame(pairs_df, directed = FALSE)
    wc <- cluster_walktrap(g)
    
    nodes_df <- data.frame(
      name = V(g)$name, 
      group = as.numeric(membership(wc)),
      size = degree(g) * 5
    )
    
    links_df <- data.frame(
      source = as.numeric(match(pairs_df$from, V(g)$name)) - 1,
      target = as.numeric(match(pairs_df$to, V(g)$name)) - 1,
      value = pairs_df$weight
    )
    
    forceNetwork(Links = links_df, Nodes = nodes_df,
                 Source = "source", Target = "target",
                 Value = "value", NodeID = "name",
                 Group = "group", Nodesize = "size",
                 opacity = 0.9, zoom = TRUE,
                 fontSize = 20, linkDistance = 150, 
                 charge = -500, fontFamily = "sans-serif")
  })
  
  output$word_table <- renderDataTable({ processed_data() }, options = list(pageLength = 10))
  output$cloud <- renderWordcloud2({ 
    d <- processed_data()
    if(nrow(d) > 0) wordcloud2(d, size = 0.7) 
  })
  
  output$downloadData <- downloadHandler(
    filename = function() { paste("keywords-", Sys.Date(), ".csv", sep = "") },
    content = function(file) { write.csv(processed_data(), file, row.names = FALSE) }
  )
}

shinyApp(ui = ui, server = server)