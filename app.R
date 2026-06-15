library(shiny)
library(tidyverse)
library(bslib)
library(DT)
library(plotly)
library(ggiraph)

data <- read_rds("data/mT_rep_DIA_tidied.rds")

all_genes <- unique(data$Genes)
#wide_data <- read_rds("data/wide_data.rds")
# wide_data <- read_rds("data/wide_summary.rds") # median values
wide_data <- read_rds("data/wide_mean.rds") # mean values

ui <- page_fillable(
  
  title = "mini Turbo",
  
  # sidebar = sidebar(
  #   
  #   # using server side selectize as can be slow with thousands of choices if client side
  #   #selectizeInput(inputId = "gene_selection", label = "select gene", choices = NULL),
  #   
  # ),
  layout_columns(col_widths = c(6,6),
    card(
      card_header(
        #class = "d-flex justify-content-between align-items-center w-100",
        span("volcano plot"),
        #  input_switch("show_info", "show more info", FALSE)
          ),
      girafeOutput("volcano_girafe")
    ),
    card(
      card_header(textOutput("one_gene_header")),
      plotOutput("one_gene")
    ),
  ),
  card(
    full_screen = TRUE,
    DT::dataTableOutput("dt")
  )#,
  #actionButton("browser", "browser")
)


server <- function(input, output, session) {

  observeEvent(input$browser, browser())
  
  options(DT.options = list(pageLength = 5))
  
   #updateSelectizeInput(session, "gene_selection", choices = all_genes, server = TRUE, selected = FALSE)
  
   selected_gene <- reactiveVal() 
   
   observe({
     selected_gene(input$volcano_girafe_selected)
     selectRows(proxy, NULL)
   }) |>
     bindEvent(input$volcano_girafe_selected)
  
   
   observe({
     selected_gene(wide_data$Gene[input$dt_rows_selected])
   }) |>
     bindEvent(input$dt_rows_selected)
    
   # observe({
   #   selected_gene(input$gene_selection)
   # }) |>
   #   bindEvent(input$gene_selection)
   
   volcano_data <- reactive({
     data |>
       filter(full_name %in% c("mT_HET", "DELTA_HET"))
   })
   
   base_volcano <- reactive({
     volcano_data() |>
       ggplot(aes(x = `logFC_mT_HET/DELTA_HET`, y = -log10(`adj_p_val_mT_HET/DELTA_HET`))) +
      # geom_point() +
       ylab("-log10(adj p value)") +
       xlab("log FC mT_HET/DELTA_HET")
   })
  
   volcano_opts <- reactive({
      list(
        if(isTruthy(selected_gene())) {
          geom_point(
            data  = subset(data, Genes == selected_gene()),
            color = "orangered", 
            size  = 5)
        },
        # if(isTruthy(selected_gene()) & input$show_info) {
        #   
        #   selected_data <- subset(data, Genes == selected_gene())
        #   
        #   geom_label(
        #     data = selected_data,
        #     aes(label = paste0(
        #       Genes,
        #       "\nadj_p_val: ", round(`adj_p_val_mT_HET/DELTA_HET`, 5),
        #       "\nlogFC: ", signif(`logFC_mT_HET/DELTA_HET`, 2)
        #     )),
        #     fill = "black",
        #     colour = "white",
        #     label.size = 0,        # removes border
        #     alpha = 0.9,
        #     label.r = unit(0.2, "lines"),  # rounded corners
        #     size = 3.5,
        #     family = "sans",
        #     lineheight = 0.9
        #   )
        # },
        theme_bw()
      )
   })
   
    output$volcano_girafe <- renderGirafe({
      p <-  base_volcano() +
        geom_point_interactive(aes(data_id = Genes, tooltip = Genes), size = 4, alpha = 0.05) +
        volcano_opts()
      
     #girafe(ggobj = p)
     
    x <- girafe(ggobj = p)
    x <- girafe_options(x,
          opts_hover(css = "fill-opacity:1;fill:orangered;stroke:red;r:5pt;"),
          opts_selection(type = "single")
          )
    x  
     
    })
    
    box_base <- reactive({
      data |>
        filter(Genes == selected_gene()) |>
        ggplot(aes(x = full_name, y = log10(value))) +
        theme_bw() +
        geom_boxplot() +
        geom_jitter(height = 0, width = 0.3) +
        xlab("") +
        ylab("log10 value") +
        theme(axis.text = element_text(size = 12))
    })
    
    output$one_gene_header <- renderText({
      if (isTruthy(selected_gene())) selected_gene()
    })
    
    # output$one_gene_girafe <- renderGirafe({
    #   req(input$gene_selection)
    #   girafe(ggobj = box_base())
    # })
    
    output$one_gene <- renderPlot({
     # req(selected_gene())
      validate(need(selected_gene(), message = "Select a gene from the volcano plot or table"))
      box_base()
    })
    
    output$dt <- DT::renderDT({
      datatable(wide_data, rownames = FALSE, selection = 'single')
    })
    
    proxy <- dataTableProxy("dt")
}

# Run the application 
shinyApp(ui = ui, server = server)
