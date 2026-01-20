library(tidyverse)
library(googlesheets4)
library(googledrive)
library(lubridate)
library(glue)

gs4_auth(cache = ".secrets", email = "hgoers@umd.edu")
drive_auth(cache = ".secrets", email = "hgoers@umd.edu")

coded_df <- read_sheet("1YHcoaU7hShwD9rGvEA1Gt1oIDz9rJh4YjeXQFxiB-nE") |>
  mutate(rebel_group = str_replace(rebel_group, "against the Government of", "in"))

var_meta_df <- read_sheet("1v03UdzVWazeugSZjlSqItyn4xGiOw_JIsdnZVIwoJWE")

all_group_df <- read_csv("active_groups.csv")

server <- function(input, output, session) {
  group_coded_df <- reactive({
    req(input$group)

    coded_df |>
      filter(rebel_group == input$group) |>
      group_by(variable) |>
      filter(ldi == max(ldi)) |>
      ungroup()
  })

  group_details_df <- reactive({
    req(input$group)

    all_group_df |>
      filter(group_name_unique == input$group)
  })

  observeEvent(input$group, {
    output$active_years <- renderUI({
      glue("<b>Active years:</b> {group_details_df()$year}") |>
        HTML()
    })
  })

  observeEvent(input$group, {
    output$territory <- renderUI({
      glue("<b>Territory:</b> {group_details_df()$territory_name}") |>
        HTML()
    })
  })

  # Update group table

  observeEvent(group_coded_df(), {
    output$group_df <- renderDT(
      group_coded_df() |>
        transmute(Variable = variable, Active = active, LDI = as_date(ldi)) |>
        distinct(),
      options = list(dom = "t", pageLength = 50),
      rownames = F
    )
  })

  # Create coding server module

  codingServer <- function(id, group = reactive(input$group), is_affil = reactive(input$is_name)) {
    moduleServer(id, function(input, output, session) {
      # Update to reflect prior coding

      observeEvent(group(), {
        if (nrow(group_coded_df()) > 0 & id %in% group_coded_df()$variable) {
          var_active <- reactive({
            req(group_coded_df())

            group_coded_df() |>
              filter(variable == id) |>
              distinct(active) |>
              pull(active)
          })

          updateRadioButtons(
            session = session,
            inputId = "active",
            selected = var_active()
          )

          var_description <- reactive({
            req(group_coded_df())

            group_coded_df() |>
              filter(variable == id) |>
              distinct(description) |>
              pull(description)
          })

          if (var_active() == "Yes") {
            updateTextAreaInput(
              session = session,
              inputId = "description",
              value = var_description()
            )
          }

          if (var_active() == "No") {
            updateTextAreaInput(
              session = session,
              inputId = "no_evidence_description",
              value = var_description()
            )
          }

          var_source_types <- reactive({
            req(group_coded_df())

            group_coded_df() |>
              filter(variable == id) |>
              pull(source_type)
          })

          updateCheckboxGroupInput(
            session = session,
            inputId = "source_types",
            selected = var_source_types()
          )

          var_source_rel <- reactive({
            req(group_coded_df())

            group_coded_df() |>
              filter(variable == id) |>
              distinct(source_rel) |>
              pull(source_rel)
          })

          updateTextAreaInput(
            session = session,
            inputId = "source_rel",
            value = var_source_rel()
          )
        } else {
          updateRadioButtons(
            session = session,
            inputId = "active",
            selected = "No"
          )

          updateTextAreaInput(
            session = session,
            inputId = "description",
            value = NULL
          )

          updateTextAreaInput(
            session = session,
            inputId = "no_evidence_description",
            value = NULL
          )

          updateCheckboxGroupInput(
            session = session,
            inputId = "source_types",
            selected = NULL
          )

          updateTextAreaInput(
            session = session,
            inputId = "source_rel",
            value = NULL
          )
        }
      })

      # Save input

      save_input <- function(group, group_detailed, var, status, summary, type, rel) {
        input_df <- tibble(
          rebel_group = group,
          rebel_group_detailed = if_else(group_detailed == "", group, paste(group, group_detailed, sep = ": ")),
          variable = var,
          active = status,
          description = summary,
          ldi = now("EST"),
          source_type = type,
          source_rel = rel
        )

        sheet_append("1YHcoaU7hShwD9rGvEA1Gt1oIDz9rJh4YjeXQFxiB-nE", input_df, sheet = 1)
      }

      observeEvent(input$submit, {
        save_input(
          group(),
          is_affil(),
          id,
          input$active,
          if_else(input$active == "Yes", input$description, input$no_evidence_description),
          input$source_types,
          input$source_rel
        )

        shinyalert::shinyalert(type = "success")
      })

      # Save files

      observeEvent(input$sources, {
        req(group())

        if (group() %in% drive_ls("REGD data files")$name) {
          map2(
            input$sources$datapath,
            input$sources$name,
            ~ drive_upload(media = .x, name = glue::glue("{id}_{.y}"), path = glue::glue("REGD data files/{group()}"))
          )
        } else {
          drive_mkdir(glue::glue("REGD data files/{group()}"))

          map2(
            input$sources$datapath,
            input$sources$name,
            ~ drive_upload(media = .x, name = glue::glue("{id}_{.y}"), path = glue::glue("REGD data files/{group()}"))
          )
        }
      })

      observeEvent(input$ne_sources, {
        req(group())

        if (group() %in% drive_ls("REGD data files")$name) {
          map2(
            input$ne_sources$datapath,
            input$ne_sources$name,
            ~ drive_upload(media = .x, name = glue::glue("{id}_ne_{.y}"), path = glue::glue("REGD data files/{group()}"))
          )
        } else {
          drive_mkdir(glue::glue("REGD data files/{group()}"))

          map2(
            input$ne_sources$datapath,
            input$ne_sources$name,
            ~ drive_upload(media = .x, name = glue::glue("{id}_ne_{.y}"), path = glue::glue("REGD data files/{group()}"))
          )
        }
      })
    })
  }

  metaServer <- function(id, group = reactive(input$group)) {
    moduleServer(id, function(input, output, session) {
      selected_var_meta <- filter(var_meta_df, variable == id)

      group_info <- reactive({
        req(group())

        filter(all_group_df, group_name_unique == group())
      })

      output$variable_name <- renderUI({
        h4(selected_var_meta$variable_name)
      })

      output$question <- renderUI({
        p(selected_var_meta$question)
      })

      output$search_terms <- renderUI({
        glue("<em>Search string: {group_info()$search_string_start} AND ({selected_var_meta$search_terms})</em>") |>
          HTML()
      })
    })
  }

  # Set up coding servers
  # Governance
  codingServer("landagg")
  metaServer("landagg")

  codingServer("conserv")
  metaServer("conserv")

  codingServer("water")
  metaServer("water")

  codingServer("migration")
  metaServer("migration")

  codingServer("food")
  metaServer("food")

  codingServer("disaster")
  metaServer("disaster")

  # Anti-governance
  codingServer("deforest")
  metaServer("deforest")

  codingServer("envdeg")
  metaServer("envdeg")

  # Institutions
  codingServer("environinst")
  metaServer("environinst")

  codingServer("disasterinst")
  metaServer("disasterinst")

  # Cooperation
  codingServer("coopgov")
  metaServer("coopgov")

  codingServer("coopDNGO")
  metaServer("coopDNGO")

  codingServer("coopINGO")
  metaServer("coopINGO")

  codingServer("coopIO")
  metaServer("coopIO")

  codingServer("foreign")
  metaServer("foreign")

  codingServer("cooprel")
  metaServer("cooprel")

  # Post-conflict
  codingServer("postconf")
  metaServer("postconf")

  codingServer("climrhet")
  metaServer("climrhet")
}
