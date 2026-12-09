#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
# needed for getting files
library(shinyFiles)
# used for activating buttons as needed
library(shinyjs)
# used for nicer switch buttons and progress bars
library(shinyWidgets)

library(bslib)
library(DT)

# create and modify excel docs for downloading
library(writexl)
library(openxlsx2)

library(awn)

library(fs)

# Separate Page for Functions Used
source('utils.R')


# # mirai parallel processing
# 
# daemons(4)                                  # once, at app start
# onStop(function() daemons(0))



# sets max file size to 30 MB to allow pkc file uploads

options(shiny.maxRequestSize = 30 * 1024^2)

# plan(multisession, workers = max(1, parallel::detectCores() - 1))

ui <- page_navbar(
  
  #allow Awesome notifications (AWN) to be used
  
  # https://github.com/JohnCoene/awn
  
  
  #### PANEL 1 UI - WORKSHEETS ######
  # Upload the Worksheets, Merge and Remove Unneeded 
  nav_panel("Worksheets",
            
            tags$head(tags$script(src = "message-handler.js")),
            
            # Sidebar for Uploading the Worksheets
            sidebarLayout(
              sidebarPanel(
                fileInput("upload_wksht", label = "Upload Worksheet Files", multiple = TRUE, accept = c(".txt")),
                
                numericInput("skip", "Rows to skip", 14, min = 0),
                
                downloadButton("download_worksheets", "Download Merged Worksheets", class = "btn-block")
                
              ),
              
              # View merged worksheets, filter by desired category, and delete unneeded rows
              
              mainPanel(
                
                # Display a list of the uploaded worksheets
                #tableOutput("wksht_files"),
                
                DT::DTOutput("merged_table"),
                
                actionButton("delete_rows_button", "Delete Selected Rows"),
                
                actionButton("rstr_tbl_bt", "Restore Original Table"),
                
                # debugging 
                # verbatimTextOutput('rows_selected'),
                # 
                # verbatimTextOutput('row_names')
              )
              )
                          
            ),
  
  #### Panel 2 UI - Annotation Files ####
  
  nav_panel("Annotation File", 
            
            # Sidebar for Uploading the Worksheets
            sidebarLayout(
              sidebarPanel(
                fileInput("upload_annotations", label = "Upload Annotation File", multiple = F, accept = c(".xlsx")),
                
                checkboxInput("checkbox_skip_merge", "Skip merge and use annotation file as is?", FALSE),
                
              ),
              
            # View Uploaded Annotation File and Choose Columns to Include or Exclude
              
              mainPanel(
                
                # Display the uploaded annotations for viewing
                DT::DTOutput("annotations_table"),
                
                
                
              )
            )
  ), 
  
  #### Panel 3 UI - Merge Annotations and Worksheet ####
  
  nav_panel("Merge Worksheets and Annotations", 
            
            DT::DTOutput("annot_wksht_merged"),
            
            downloadButton("download_merged_annotations", "Download Merged Annotations", class = "btn-block")
            
            # mainPanel(
            #   DT::DTOutput("annot_wksht_merged")
            # )
  ), 
  
  #### Panel 4 UI - DCC and FASTQ Files ####
  
  nav_panel("DCC and FASTQ Files", 
            
            
            shinyjs::useShinyjs(),
            
            useAwn(),
            
            sidebarLayout(

              sidebarPanel(
                shinyDirButton("dir_dcc", "Choose folder containing ALL dccs and FASTQ.gz files", "Select a folder"),
                
                verbatimTextOutput("path_dcc", placeholder = TRUE),
                
                
                shinyDirButton("dir_out", "Choose folder to move unwanted DCC and FASTQ Files to", "Select a folder"),
                
                verbatimTextOutput("path_out", placeholder = TRUE),
                
                # the following button is controlled by shinyjs
                # should be greyed out and inactive unless both file locations are selected.
                
                actionButton("move_files", "Move Files")
                
              ),
              
              mainPanel(
                
                DT::DTOutput("DCC_FastQ_Mappings"),
                        
                downloadButton("download_dcc_map", "Download Table", class = "btn-block")
                        
                ),
              
              
              
              
              #### NOTE FOR LATER 
              
              # Add Warnings: Num DCC Files Not found, Num FASTQ Files not found. Is Num FASTQ Even? Warn if odd.
              
              # Might want to Modify Table to have a warnings column and highlight issues in red.
              
            )),
  
  
  #### Panel 5 UI - GEO Sample records ####
  
  nav_panel("Create GEO Sample Records", 
            
            sidebarLayout(
              
              sidebarPanel(
              
              # Upload PKC File
                
                fileInput("upload_pkc", label = "Upload PKC File", multiple = F, accept = c(".pkc")),
                
                #textInput("annot_file_name", label = "Name Output Annotation File:", value = "Annotation_File"),
                
                div(
                  class = "input-group",
                  tags$label("Name Output Annotation File:"),
                  div(
                    class = "input-group",
                    tags$input(
                      id = "annot_file_name", type = "text", class = "form-control",
                      value = "Annotation_File", width = "50%"
                    ),
                    #textInput("annot_file_name", label = NULL, placeholder = "my_GEO_samples", width = "30%", value = "Annotation_File"),
                    span(class = "input-group-text", ".xlsx")
                  )
                ),


              # Set Library Strategy, Molecule, single or paired-end, instrument model, and description 

                  fluidRow(
                  textInput("library_strat", label = "Library Strategy", value = "Spatial Transcriptomics"),
              
                  textInput("organism", label = "Organism", value = "Homo sapiens"),
                  
                  style = "margin-top: 25px;"
                ),

                
                fluidRow(
                  
                  selectInput("molecule", label = "Molecule     ",
                              list("total RNA", "polyA RNA", "nuclear RNA", "cytoplasmic RNA", "genomic DNA", "protein", "other")),
              
                  selectInput("single_or_paired", label = "Single or Paired-end?", list("paired-end", "single-end")),
                
                  selectInput("instrument_model", label = "Instrument Model", choices = get_instrument_list())
                              
                ),
              
              # Set Tissue, Cell Line, and Cell Type Columns
              
                textOutput("choose_req_attributes"),
              
              fluidRow(
              
                selectInput("tissue_col", label = "Select Tissue (or NA)", choices = NULL),
              
                selectInput("cell_line_col", label = "Select Cell Line (or NA)", choices = NULL),
              
                selectInput("cell_type_col", label = "Select Cell Type (or NA)", choices = NULL)
                
                ),
              
              # Choose Other Attribute Columns to Include
              
              fluidRow(
                
                selectInput("other_attr_cols", "Select other Attribute Columns to include",
                                   choices = NULL, multiple = TRUE)
                
              ),
              
              ), 
              
              mainPanel(
                
                # Generated Table of GEO Sample Records
                  
                  DT::DTOutput("GEO_sample_records"),
                  
                  downloadButton("download_GEO_sample", "Download Table", class = "btn-block")
                
              ),
              
              )
            
            ), 
  
  
  #### Panel 6 UI - Create Final Output ####
  
  nav_panel("Create Final Output",
            
            sidebarLayout(
              
              sidebarPanel(
                
                shinyDirButton("select_save_dir", "Select Location to Save Output Files", "Select a folder"),
                
                verbatimTextOutput("path_save_dir"),
                
                
    
                shinyWidgets::switchInput(
                  inputId = "file_operation",
                  label = "Move or Copy?",
                  value = TRUE,
                  onLabel = "Move",
                  offLabel = "Copy",
                  onStatus = "success",
                  offStatus = "warning",
                  handleWidth = '100px'
                ),
                
                textOutput("file_operation_info"),
                
                
                
                column(width =7,
                       
                  progressBar("pb_create_output", value = 0, display_pct = TRUE),
                  actionButton("create_output", "Create Output Folder"),
                  
                  ),
                
               
                
                column(width = 7,
                       
                  progressBar("pb_checksums", value = 0, display_pct = TRUE),
                  actionButton("gen_checksum", "Generate MD5 Checksums"),
                  
                  ),
                
                
                
                downloadButton("download_GEO_submission", "Download Geo Submission",
                               style = "margin-top: 25px;")

                
              ),
              
              mainPanel(
                
                fluidRow(DT::DTOutput("MD5_Checksum_FASTQ_Table"),
                         
                         DT::DTOutput("MD5_Checksum_Other_Table")
                         
                         ),
                
                downloadButton("download_MD5_Checksum", "Download Tables", class = "btn-block")
                
                
              )
            )),
  
  title = "GEO Submission Tools", 
  id = "page", 
)


####### SERVER ########

server <- function(input, output, session) {
  
  rows_to_delete <- reactiveValues(rows = c())
  
  
  # Expose Vector as reactive expression
  
  stored_rows_to_delete <- reactive({
    rows_to_delete$rows
  })
  
  #### Panel 1 - Upload Worksheets ####
  
  wksheet_data <- reactive({
    
    # require that the worksheets be uploaded
    req(input$upload_wksht)
    
    # read in all of the wksht files
    dfs <- read_in_wkshts(files = input$upload_wksht, skip = input$skip)
    
    #return dfs
    dfs
    
  })
  
 #### Panel 1 - Output Wksheets ####
  
  ## List all uploaded files
  output$wksht_files <- renderTable(input$upload_wksht)
  
  # merge the worksheets
  wksheet_merged <- reactive({
    rows <- stored_rows_to_delete()
    
    req(wksheet_data())
    
    data <- merge_wksht_files(files = wksheet_data())
    
    if(length(rows) > 0){
      data <- data[!row.names(data) %in% rows, ]
    }
    #return data
    data
  })
  
  
  output$merged_table <- DT::renderDT({
    
    
    data <- wksheet_merged()
    
  
    DT::datatable(data, selection = "multiple", 
               options = list(extensions = 'Scroller',
                              deferRender = TRUE,
                              scrollY = 500,
                              scroller = TRUE)
               )
  })
  
  
  # Allow the user to download the merged worksheets
  output$download_worksheets <- downloadHandler(
    
    filename = "merged_worksheets.xlsx",
    content = function(file) {
      write_xlsx(wksheet_merged(), file)
    }
    
  )
    

  
  
  #### Panel 1 - Delete Table Rows Logic #####

  ##### DEBUGGING Selected rows #####
  
  # # print the selected indices
  # output$rows_selected = renderPrint({
  #   s = input$merged_table_rows_selected
  #   if (length(s)) {
  #     cat('These rows were selected:\n\n')
  #     cat(s, sep = ', ')
  #   }
  # })
  # 
  # 
  # output$row_names = renderPrint({
  #   s = input$merged_table_rows_selected
  #   if (length(s)) {
  #     cat('These row names were selected:\n\n')
  #     df <- wksheet_merged()
  #     r <- rownames(df[s, ])
  #     cat(r, sep = ', ')
  #   }
  # })
  
  
  # Observe Delete Button Click
  
  observeEvent(input$delete_rows_button, {
    
    new_vals <- isolate(input$merged_table_rows_selected)
    
    req(length(input$merged_table_rows_selected) > 0)
    
    df <- wksheet_merged()
    
    new_rows <- rownames(df[new_vals, ])
    
    rows_to_delete$rows <- c(rows_to_delete$rows, new_rows)

  })
  
  # Observe Restore Button Click
  
  observeEvent(input$rstr_tbl_bt, {
    
    rows_to_delete$rows <- c()
    
  })
  
  
  
  #### Panel 2 - Upload Annotations File ####
  
  
  annotations_data <- reactive({
    
    # require that the worksheets be uploaded
    req(input$upload_annotations)
    
    annot_path <- input$upload_annotations$datapath[1]
    
    # read in the annotation files
    df <- readxl::read_xlsx(path = annot_path)
    
    #return annotations
    df
    
  })
  
  
  
  output$annotations_table <- DT::renderDT({
    data <- annotations_data()
    DT::datatable(data, selection = "multiple", 
                  options = list(extensions = 'Scroller',
                                 deferRender = TRUE,
                                 scrollY = 500,
                                 scroller = TRUE)
    )
  })
  
  
  #### Panel 3 - Merge Worksheets and Annotations ######

  annot_wksh_merge_data <- reactive({
    
    # require that the annotations be uploaded

    req(input$upload_annotations)
  
    # if checkbox is marked, use annotations directly, otherwise, merge if wksheets uploaded. 
    
    if(input$checkbox_skip_merge){
      df <- annotations_data()
    } else{
      req(input$upload_wksht)
      
      df <- merge_wksht_annot(wksht = wksheet_merged(), annot = annotations_data())
      
    }
    
    df

    
  })
  
  output$annot_wksht_merged <- DT::renderDT({
    data <- annot_wksh_merge_data()
    DT::datatable(data, selection = "multiple", 
                  options = list(extensions = 'Scroller',
                                 deferRender = TRUE,
                                 scrollY = 500,
                                 scroller = TRUE,
                                 fillContainer = TRUE)
    )
  })
  
  
  # Allow the user to download the resulting merged file 
  output$download_merged_annotations<- downloadHandler(
    
    filename = "merged_annotations.xlsx",
    content = function(file) {
      write_xlsx(annot_wksh_merge_data(), file)
    }
    
  )
  
  
  #### Panel 4 - DCCs and FASTQ Files #####
  
  volumes <- c(Home = fs::path_home(), "R Installation" = R.home(), getVolumes()())
  
  
  ## Panel 4 - Side Tab ##
  
  # for the FastQ and dcc directory
  
  shinyDirChoose(input, "dir_dcc", roots = volumes, session = session)
  
  # Get path of directory
  
  selected_dir_dcc <- reactive({
    req(input$dir_dcc)
    parseDirPath(volumes, input$dir_dcc)
  })
  
  # print path of directory
  
  output$path_dcc <- renderPrint({
    # returns input if available, otherwise, returns default message
    
    if(is.integer(input$dir_dcc)){
      "Please select a file."
    } else{
      selected_dir_dcc()

    }
    
  })
  
  
  
  # for the output directory to save unwanted files to
  
  shinyDirChoose(input, "dir_out", roots = volumes, session = session)
  
  # Get path of directory to move unwanted dcc and fastq files to
  
  selected_dir_out <- reactive({
    req(input$dir_out)
    parseDirPath(volumes, input$dir_out)
  })
  
  # print path of directory out
  
  output$path_out <- renderPrint({
    req(selected_dir_out())
    selected_dir_out()
  })
  
  
  ## Activate the action button when conditions are met
  
  observe({
    
    # if either file selection has no input
    if(is.integer(input$dir_dcc) | is.integer(input$dir_out)){
      # disable the dir dcc button
      shinyjs::disable("move_files")
    } else{
      shinyjs::enable("move_files")
    }
  })
  
  # output$move_files <- renderUI({
  #   
  #   # if both files are selected
  #     if(is.integer(input$dir_dcc) | is.integer(input$dir_out)){
  #       "To move files, please select both files." 
  #     } else{
  #       selected_dir_dcc()
  #     
  #   }
  #   
  #     # make action button appear
  #     # actionButton("move_files", "Move Files")
  #   
  #    # otherwise, print default message about need to select files.
  #   
  # })

  
  ## Panel 4 - Main Tab ##
  
  # create DF from DCC inputs
  DCC_table_data <- reactive({
    req(input$dir_dcc)
    req(input$upload_wksht)
    req(input$upload_annotations)
    
    DCC_table <- make_dcc_fastq_mappings(folder = selected_dir_dcc(), merged_annotations = annot_wksh_merge_data())
    
    DCC_table
  })
  
  
  
  
  
  # Create DCC FASTQ Table
  output$DCC_FastQ_Mappings <- DT::renderDT({
    data <- DCC_table_data()
    DT::datatable(data, selection = "multiple", 
                  options = list(extensions = 'Scroller',
                                 deferRender = TRUE,
                                 scrollY = 500,
                                 scroller = TRUE,
                                 fillContainer = TRUE)
    )
  })
  
  # allows user to download the table generated
  
  output$download_dcc_map <- downloadHandler(
    
    filename = "DCC_FASTQ_Table.xlsx",
    content = function(file) {
      write_xlsx(DCC_table_data(), file)
    }
    
  )
  
  ## Panel 4: Move unwanted files to new location
  
  observeEvent(input$move_files, {
    
    dcc_file_table <- DCC_table_data()
    dcc_files_dir <- selected_dir_dcc()
    
    n_files <- length(list.files(path = dcc_files_dir, pattern = "\\.(dcc|gz)$", recursive = T, full.name = T))
    
    # count all of the non-na values. 
    n_keep <- sum(!is.na(unlist((dcc_file_table[2:ncol(dcc_file_table)]))))
    
    n_files_to_move <- n_files - n_keep
    
    message <- paste0("Are you sure you wish to move ", as.character(n_files_to_move), " files to the selected folder?")
      
    ask(
      "confirm_move", # id of input
      p(message)
    )
  })
  
  observeEvent(input$confirm_move, {
    #print(input$confirm_move)
    
    if(input$confirm_move){
      # get the dcc file table, dir input, and dir output
      dcc_file_table <- DCC_table_data()
      dcc_files_dir <- selected_dir_dcc()
      dcc_files_out <- selected_dir_out()
      
      # extract the list of SampleIDs to keep
      dcc_list_keep <- dcc_file_table$Sample_ID
      
      
      # get all dcc and fastq files
      files_all <- list.files(path = dcc_files_dir, pattern = "\\.(dcc|gz)$", recursive = T, full.name = T)

      # create list of files to keep
      
      keep_list <- unlist(dcc_file_table[2:ncol(dcc_file_table)], use.names = FALSE)

      
      # create data table,set all files not in keep_list to move
      
      files_to_move <- as.data.frame(files_all) |> mutate(move = !(basename(files_all) %in% keep_list))
      
      files_to_move <- files_to_move[files_to_move$move, ]
      
      for(file in files_to_move$files_all){
        
        filename <- basename(file)
        extension <- tools::file_ext(filename)
        name <- tools::file_path_sans_ext(filename)
        
        
        dest <- file.path(dcc_files_out, basename(file))
        # adds numbers if multiple duplicate files are detected.
        i <- 1
        
        while(file.exists(dest)){
          new_filename <- paste0(name, "_", i, ".", extension)
          dest <- file.path(dcc_files_out, new_filename)
          i <- i + 1
        }
        # if files have duplicate names, do not overwrite. 
        file.rename(from = file, to = dest)
      }
      
    }
    
  })
  
  
  
  
  #### Panel 5 - GEO Sample table ####
  
  
  # get PKC file name
  
  pkc_name <- reactive({
    
    # require that the worksheets be uploaded
    req(input$upload_pkc)
    
    name <- input$upload_pkc$name
    
    #return name
    name
    
  })
  
  
  # Reactive that gets the possible attribute columns available. 
  
  attribute_cols_list <- reactive({
    
    # req that the merged annotation file exist.
    
    req(annot_wksh_merge_data())
    
    # get the list of column names, excluding columns that cannot be attributes, like Sample_ID
    
    excluded_names <- get_excluded_cols()
    
    attr_list <- colnames(annot_wksh_merge_data())[!colnames(annot_wksh_merge_data()) %in% excluded_names]
    
    #add NA as an option.
    
    attr_list <- c("NA", attr_list)
    
    attr_list
    
  })
  
  # get the attribute column list after selecting required columns
  
  other_attr_cols_list <- reactive({
    req(attribute_cols_list())
    
    
    attr_list <- attribute_cols_list()
    
    # need to remove "NA" as it is not an allowed column name
    
    excluded_names <- c(input$tissue_col, input$cell_line_col, input$cell_type_col, "NA") |> unique()
    
    attr_list <- attr_list[!attr_list %in% excluded_names]
    
  })
  
  
  # Updates selection inputs based on the attribute col list
  
  observeEvent(attribute_cols_list(), {

    # get the choices
    
    updateSelectInput(inputId = "tissue_col", choices = attribute_cols_list())
    
    updateSelectInput(inputId = "cell_line_col", choices = attribute_cols_list())
    
    updateSelectInput(inputId = "cell_type_col", choices = attribute_cols_list())
    
    
  })
  
  
  observeEvent(other_attr_cols_list(), {
    
    # get the choices
  
    updateSelectInput(inputId = "other_attr_cols", choices = other_attr_cols_list())
    
  })
  
  geo_sample_data <- reactive({
    
    # require the annotations, DCC datafiles, and PKC name
    req(annot_wksh_merge_data())
    req(DCC_table_data())
    req(pkc_name())
    
    
    sample_records <- create_GEO_sample_records(annotations = annot_wksh_merge_data(),
                                                dcc_fastq_map = DCC_table_data(),
                                                PKC_file_name = pkc_name(),
                                                annot_file_name = input$annot_file_name,
                                                library_strat = input$library_strat,
                                                organism = input$organism,
                                                molecule = input$molecule, 
                                                single_or_paired = input$single_or_paired,
                                                instr_model = input$instrument_model,
                                                tissue_col = input$tissue_col,
                                                cell_line_col = input$cell_line_col,
                                                cell_type_col = input$cell_type_col,
                                                other_attr_cols = input$other_attr_cols)

    
    
    sample_records
    })
  
  output$GEO_sample_records <- DT::renderDT({
    
    
    data <- geo_sample_data()
    
    
    DT::datatable(data, selection = "multiple", 
                  options = list(extensions = 'Scroller',
                                 deferRender = TRUE,
                                 scrollY = 500,
                                 scrollX = TRUE,
                                 autowidth = FALSE,
                                 scroller = TRUE,
                                 fillContainer = TRUE)
    )
  })
  
  
  output$download_GEO_sample <- downloadHandler(
    
    filename = "GEO_Sample_Table.xlsx",
    content = function(file) {
      write_xlsx(geo_sample_data(), file)
    }
    
  )
  
  # col_order <- c("library_name", "title", "library strategy", "organism", "cell type", "segment label", 
  #                "Roi", "molecule", "single or paired-end", "instrument model", "description")
  
  
  
  
  #### Panel 6 - Generate Checksums ####### 
  
  # Allow selection of directory to save
  
  shinyDirChoose(input, "select_save_dir", roots = volumes, session = session)
  
  # Get path of directory
  
  selected_save_dir <- reactive({
    req(input$select_save_dir)
    parseDirPath(volumes, input$select_save_dir)
  })
  
  # print path of directory
  
  output$path_save_dir <- renderPrint({
    # returns input if available, otherwise, returns default message
    
    if(is.integer(input$select_save_dir)){
      "Please select a file."
    } else{
      selected_save_dir()
      
    }
    
  })
  
  
  
  # Explain file move or copy selection
  
  output$file_operation_info <- renderText({
    if (input$file_operation) {
      "Move files: Faster, but original directory structure is lost."
    } else {
      "Copy files: Slower, but original files are preserved."
    }
  })
  
  
  ## Activate the Create Output Files button when Conditions are Met
  
  observe({
    
    # if the file selection has no input and a dcc file source has not been selected
    if(is.integer(input$select_save_dir) | is.integer(input$dir_dcc)){
      # disable the dir dcc button
      shinyjs::disable("create_output")
    } else{
      shinyjs::enable("create_output")
    }
  })
  
  
  
  ## On Button Click - Copy or Move Output Files to new location
  
  # Confirm Copy/Move
  
  observeEvent(input$create_output, {
    
    dcc_file_table <- DCC_table_data()
    
    
    n_files <- length(list.files(path = dcc_files_dir, pattern = "\\.(dcc|gz)$", recursive = T))
    
    # count all of the non-na values. 
    n_keep <- sum(!is.na(unlist((dcc_file_table[2:ncol(dcc_file_table)]))))
    
    switch_copy_move <- if(input$file_operation){"move "} else {"copy "}
    
    
    message <- paste0("Are you sure you wish to create the ouput folder and ", switch_copy_move, as.character(n_keep), " files?")
    
    ask(
      "confirm_create_output", # id of input
      p(message)
    )
  })
  
  # On confirmation, create output
  
  observeEvent(input$confirm_create_output, {
    
    switch_copy_move <- if(input$file_operation){"Moving "} else {"Copying "}
    
    m <- paste0(switch_copy_move, " files") # "Moving files" or "Copying files" as needed

    if(input$confirm_create_output){
      
      create_output_folder(save_dir = selected_save_dir(), 
                           move_or_copy = input$file_operation, 
                           pkc = input$upload_pkc,
                           annot_wksh_merge_data = annot_wksh_merge_data(),
                           annot_file_name = input$annot_file_name,
                           dcc_fastq_folder = selected_dir_dcc()
                           )
      

  }
    })
  
  # On button press, create MD5 checksums for files in output folder
  
  observeEvent(input$gen_checksum, {
    
    n_files <- length(list.files(path = paste0(selected_save_dir(), "/files_for_GEO_submission"), 
                                 pattern = "\\.(dcc|gz|xlsx|pkc)$", 
                                 recursive = T))
    
    message <- paste0("Are you sure you wish to generate checksums for ", as.character(n_files), " files? This may take some time.")
    
    ask(
      "confirm_gen_checksums", # id of input
      p(message)
    )
    
  })
  
  # On Yes, Proceed to generate checksums
  
  # set up checksums value to be modified later
  
  checksums <- reactiveVal(NULL)
  
  
  observeEvent(input$confirm_gen_checksums, {
    
    dir_loc <- paste0(selected_save_dir(), "/files_for_GEO_submission")
    
    # calculate, store to checksums
    checksums(calculate_MD5_checksums(dir_loc))
    
  })
  
  # get processed files table
  
  checksums_proc_df <- reactive({
    req(checksums())
    
    df <- checksums()
    
    #checksums for processed dfs
    checksums_proc_df <- data.frame(FileNameFastQ = df$FileNameFastQ, 
                                    MD5_Checksum_FastQ = df$MD5_Checksum_FastQ)
    
  })
  
  # get raw files checksum table
  
  checksums_raw_df <- reactive({
    req(checksums())
    
    df <- checksums()
    
    #checksums for raw datafiles
    checksums_raw_df <- data.frame(FileNameProcessed = df$FileNameProcessed, 
                                   MD5_Checksum_Processed = df$MD5_Checksum_Processed)
    
  })
    
    
    
    output$MD5_Checksum_FASTQ_Table <- DT::renderDT({
      data <- checksums_proc_df()
      DT::datatable(data, selection = "multiple", 
                    options = list(extensions = 'Scroller',
                                   deferRender = TRUE,
                                   scrollY = 500,
                                   scroller = TRUE,
                                   fillContainer = TRUE)
      )
    })
    
    output$MD5_Checksum_Other_Table <- DT::renderDT({
      data <- checksums_raw_df()
      DT::datatable(data, selection = "multiple", 
                    options = list(extensions = 'Scroller',
                                   deferRender = TRUE,
                                   scrollY = 500,
                                   scroller = TRUE,
                                   fillContainer = TRUE)
      )
    })
    
  
  
  
  # Create Workbook and input
  
  GEO_submission <- reactive({
    req(checksums_proc_df)
    req(checksums_raw_df)
    req(geo_sample_data)
    
    
    annot_file_name   <- input$annot_file_name
    other_attr_cols   <- input$other_attr_cols
    geo_sample_data   <- geo_sample_data()
    checksums_raw_df  <- checksums_raw_df()
    checksums_proc_df <- checksums_proc_df()
    
    
    # load the workbook template
    wb <- openxlsx2::wb_load(file = paste0(getwd(), "/input_data/seq_template.xlsx"))
    
    # save a temporary copy of the workbook at the destination for modification
    
    openxlsx2::wb_save(wb, file = paste0(getwd(), "/input_data/temp_seq_template.xlsx"))
    
    
    nrows_geo <- nrow(geo_sample_data)
    
    # print(nrows_geo)
    
    # get number of attribute cols to add
    
    n_attr_cols <- length(input$other_attr_cols)
    
    # print(n_attr_cols)
    
    
    if(n_attr_cols > 0){
      #shift the header left requisite number of rows 
        insert_cells(paste0(getwd(), "/input_data/temp_seq_template.xlsx"), "Metadata", "H38", as.character(n_attr_cols), shift = "right")
    }
    
    # insert entire row at position 40
    insert_cells(paste0(getwd(), "/input_data/temp_seq_template.xlsx"), "Metadata", "40:40", as.character(nrows_geo), shift = "down")
    
    # load the workbook template
    wb <- openxlsx2::wb_load(file = paste0(getwd(), "/input_data/temp_seq_template.xlsx"))
    
    
    
    # add the sample data up to ROI
    
    wb$add_data(
      sheet     = "Metadata",
      x         = geo_sample_data[, 1:9],
      start_col = "A",
      start_row = 39,
      col_names = F
    )
    
    # add attribute cols if needed
    if(n_attr_cols > 0){
      wb$add_data(
        sheet     = "Metadata",
        x         = geo_sample_data[, 10:(9+n_attr_cols)],
        start_col = openxlsx::int2col(10),
        start_row = 38, # must be up one row higher because col names are being copied. 
        col_names = T
      )
      
    }
    
    # add remainder after attribute cols
    wb$add_data(
      sheet     = "Metadata",
      x         = geo_sample_data[, (10+n_attr_cols):ncol(geo_sample_data)],
      start_col = openxlsx::int2col(10+n_attr_cols),
      start_row = 39,
      col_names = F
    )
    
    # add MD5 Checksums
    
    wb$add_data(
      sheet     = "MD5 Checksums",
      x         = checksums_raw_df,
      start_col = "A",
      start_row = 9,
      col_names = F
    )
    
    
    wb$add_data(
      sheet     = "MD5 Checksums",
      x         = checksums_proc_df,
      start_col = "F",
      start_row = 9,
      col_names = F
    )
    
    # need to add PAIRED-END Experiments
    
    paired_end <- geo_sample_data |> select(starts_with("FASTQ"))
    
    adj_rows <- 0 # no adjustment till needed
    for(n in 1:ncol(paired_end)){
      
      if(n%%2 == 1){
        start <- "A" # if odd
      } else {
        start <- "B" # if even
      }
      
      wb$add_data(
        sheet     = "Metadata",
        x         = paired_end[,n],
        start_col = start,
        start_row = 66 + nrows_geo + adj_rows, # adjust start point based on number of rows added
        col_names = F
      )
      
      if(n%%2 == 0){ # if even, adjust starting position to keep adding below for the next pair
        adj_rows <- adj_rows + nrow(paired_end)
      }
      
    }
    
    
    wb$add_data(
      sheet     = "Metadata",
      x         = paired_end[,1:2],
      start_col = "A",
      start_row = 66 + nrows_geo, # adjust start point based on number of rows added
      col_names = F
    )
    
    
  })
  
  # copy back in the rest of the page

  
  # Allow Download of Final GEO Submission Excel
  
  output$download_GEO_submission <- downloadHandler(
    
    filename = paste0("GEO_Submission_", Sys.Date() ,".xlsx"),
    content = function(file) {
      openxlsx2::wb_save(GEO_submission(), file)
    }
  )
    
  
  

}

shinyApp(ui = ui, server = server)