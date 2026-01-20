library(DT)
library(glue)
library(tidyverse)
library(shinyjs)

metaUI <- function(id) {
  
  fluidRow(
    
    column(
      
      12,
      
      uiOutput(NS(id, "variable_name")),
      
      uiOutput(NS(id, "question")),
      
      uiOutput(NS(id, "search_terms"))
      
    )
    
  )
  
}

codingUI <- function(id) {
  
  tagList(
    
    radioButtons(
      inputId = NS(id, "active"),
      label = NULL,
      choices = c("Yes", "No"),
      selected = "No",
      inline = T,
      width = "100%"
    ),
    
    conditionalPanel(
      
      "input.active == 'No'",
      
      ns = NS(id), 
      
      textAreaInput(
        inputId = NS(id, "no_evidence_description"),
        label = "Please provide a brief description:",
        placeholder = "Please provide a brief note of your search.",
        width = "100%"
      ),
      
      fileInput(
        inputId = NS(id, "ne_sources"), 
        label = "Upload any sources that may be relevant but are not in English:",
        multiple = T,
        width = "100%"
      )
      
    ),
    
    conditionalPanel(
      
      "input.active == 'Yes'",
      
      ns = NS(id),
      
      textAreaInput(
        inputId = NS(id, "description"),
        label = "Please provide a brief description:",
        placeholder = "Please include the years of operation.",
        width = "100%"
      ),
      
      fileInput(
        inputId = NS(id, "sources"), 
        label = "Upload your sources:",
        multiple = T,
        width = "100%"
      ),
      
      checkboxGroupInput(
        inputId = NS(id, "source_types"),
        label = "Select the type of sources you provided:",
        choices = c("Peer reviewed journal article",
                    "Non-peer reviewed journal article",
                    "Peer reviewed books",
                    "Non-peer reviewed books",
                    "Dissertations and Masters thesis",
                    "Policy reports",
                    "News reports",
                    "Other publication websites, blogs)")
      ),
      
      textAreaInput(
        inputId = NS(id, "source_rel"),
        label = "Concerns about source reliability:",
        width = "100%"
      )
      
    ),
    
    actionButton(
      inputId = NS(id, "submit"),
      label = "Submit", 
      style="color: #fff; background-color: #15AC8E; border-color: #15AC8E"
    )
    
  )
  
}

ui <- fluidPage(
  
  useShinyjs(),
  
  theme = bslib::bs_theme(bootswatch = "flatly"),
  
  titlePanel("Rebel Environmental Governance"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        
        inputId = "group",
        label = "Rebel group",
        choices = read_csv("active_groups.csv") |> pull(group_name_unique),
        width = "100%"
        
      ),
      
      textAreaInput(
        
        inputId = "is_name", 
        label = "Name of the affiliate IS group(s):"
        
      ),
      
      uiOutput("active_years"),
      
      uiOutput("territory"),
      
      DTOutput("group_df")
      
    ),
    
    mainPanel(
      
      tabsetPanel(
        
        id = "tabset",
        
        tabPanel(
          
          "Governance",
          
          br(),
          
          "Governance variables aim to capture activities by rebel actors by category. These can be actions taken directly by the rebel actor OR facilitated through cooperation with the state, NGO, IGO, or religious organization (see cooperation).",
          
          metaUI("landagg"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("landagg")
              
            )
            
          ),
          
          br(),
          
          metaUI("conserv"),
          
          br(),
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("conserv")
              
            ),
            
            br(),
            
            br()
            
          ),
          
          metaUI("water"),
          
          br(),
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("water")
              
            ),
            
            br(),
            
            br()
            
          ),
          
          metaUI("migration"),
          
          br(),
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("migration")
              
            ),
            
            br(),
            
            br()
            
          ),
          
          metaUI("food"),
          
          br(),
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("food")
              
            ),
            
            br(),
            
            br()
            
          ),
          
          metaUI("disaster"),
          
          br(),
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("disaster")
              
            ),
            
            br(),
            
            br()
            
          )
          
        ),
        
        tabPanel(
          
          "Anti-governance",
          
          br(), 
          
          metaUI("deforest"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("deforest")
              
            )
            
          ),
          
          br(),
          
          metaUI("envdeg"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("envdeg")
              
            )
            
          )
          
        ),
        
        tabPanel(
          
          "Institutions",
          
          br(), 
          
          metaUI("environinst"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("environinst")
              
            )
            
          ),
          
          metaUI("disasterinst"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("disasterinst")
              
            )
            
          )
          
        ),
        
        tabPanel(
          
          "Cooperation",
          
          br(),
          
          p("Did the armed group cooperate with any of the following entities in implementing environmental or climate adaptation projects?"),
          
          br(),
          
          metaUI("coopgov"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("coopgov")
              
            )
            
          ),
          
          metaUI("coopDNGO"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("coopDNGO")
              
            )
            
          ),
          
          metaUI("coopINGO"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("coopINGO")
              
            )
            
          ),
          
          metaUI("coopIO"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("coopIO")
              
            )
            
          ),
          
          metaUI("foreign"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("foreign")
              
            )
            
          ),
          
          metaUI("cooprel"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("cooprel")
              
            )
            
          )
          
        ),
        
        tabPanel(
          
          "Post-conflict",
          
          br(),
          
          p("Organizations have varied trajectories at the official end of conflict or breaks in conflict (according to UCDP). Some rebel actors stay armed but do not fight. Others integrate into or take control of local government. These variables capture information we will use to address the post-conflict governance behavior of armed actors at a later date."),
          
          br(), 
          
          metaUI("postconf"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("postconf")
              
            )
            
          )
          
        ),
        
        tabPanel(
          
          "Other variables",
          
          br(),
          
          metaUI("climrhet"),
          
          br(), 
          
          fluidRow(
            
            column(
              
              12,
              
              codingUI("climrhet")
              
            )
            
          )
          
        )
        
      )
      
    )
    
  )
  
)