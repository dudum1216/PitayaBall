# PitayaBall interactive game
# Put the Excel workbooks in ./data and character/tool images in ./assesst.

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("Install Shiny first: install.packages('shiny')")
}
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')")
}

library(shiny)

ATTRIBUTES <- c("Dexterity", "Strength", "Faith", "Intelligence", "Arcane",
                "Endurance", "Discipline", "Burst", "Rich")
MODES <- c("Night", "Rain", "Wind", "Heat", "Snow", "Weight", "Complexity")
MODE_SELECTION_PROBABILITY <- 0.30
SPECIFIC_TOOL_WEIGHT <- 2
RELATIONSHIP_ADJUSTMENT_PROBABILITY <- 0.70
LUCK_RANGE <- 5

APP_DIR <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
DATA_DIR <- file.path(APP_DIR, "data")
ASSET_DIR <- if (dir.exists(file.path(APP_DIR, "assesst"))) {
  file.path(APP_DIR, "assesst")
} else {
  file.path(APP_DIR, "assets")
}
if (dir.exists(ASSET_DIR)) {
  try(shiny::addResourcePath("pitaya-assets", ASSET_DIR), silent = TRUE)
}

clean_text <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x
}

normalise_mode <- function(x) {
  x <- clean_text(x)
  x[tolower(x) %in% c("compexity", "complexity")] <- "Complexity"
  x
}

find_workbook <- function(stems) {
  if (!dir.exists(DATA_DIR)) stop("I could not find the data/ folder.")
  files <- list.files(DATA_DIR, full.names = TRUE, recursive = FALSE)
  keep <- tolower(tools::file_path_sans_ext(basename(files))) %in% tolower(stems) &
    tolower(tools::file_ext(files)) %in% c("xlsx", "xls")
  found <- files[keep]
  if (!length(found)) {
    stop("Missing workbook in data/: ", paste0(stems[[1]], ".xlsx"),
         if (length(stems) > 1) paste0(" (also accepted: ", paste(stems[-1], collapse = ", "), ")") else "")
  }
  found[[1]]
}

read_table_from_workbook <- function(stems, required, optional = character(), aliases = list()) {
  path <- find_workbook(stems)
  sheets <- readxl::excel_sheets(path)
  tables <- lapply(sheets, function(sheet) {
    x <- as.data.frame(readxl::read_excel(path, sheet = sheet, .name_repair = "minimal"),
                       stringsAsFactors = FALSE)
    names(x) <- trimws(names(x))
    x
  })
  names(tables) <- sheets
  matches <- which(vapply(tables, function(x) {
    all(vapply(required, function(nm) {
      any(c(nm, aliases[[nm]]) %in% names(x))
    }, logical(1)))
  }, logical(1)))
  if (!length(matches)) {
    details <- vapply(names(tables), function(sh) {
      paste0(sh, " [", paste(names(tables[[sh]]), collapse = ", "), "]")
    }, character(1))
    stop("No worksheet in ", basename(path), " has required columns: ",
         paste(required, collapse = ", "), ". Worksheets found: ",
         paste(details, collapse = "; "))
  }
  out <- tables[[matches[[1]]]]
  for (nm in optional) if (!nm %in% names(out)) out[[nm]] <- NA_character_
  out
}

load_game_data <- function() {
  chars <- read_table_from_workbook("CharacterXAttribute",
    c("PitayaID", "OfficialName", "NickName", "Attribute", "Value"))
  buffs <- read_table_from_workbook("ModeXBuff", c("Attribute", "BattleMode", "BuffDirection"))
  relations <- read_table_from_workbook("Relationship",
    c("MainCharacter", "Relationship", "TargetCharacter"),
    optional = c("MainCharacterLine", "TargetCharacterLine"),
    aliases = list(Relationship = "Relationshp"))
  if (!"Relationship" %in% names(relations) && "Relationshp" %in% names(relations)) {
    names(relations)[names(relations) == "Relationshp"] <- "Relationship"
  }
  tools_data <- read_table_from_workbook(c("ToolXEffect", "ToolXAttribute"),
    c("Tool", "EffectTarget", "EffectDirection", "Cost", "Rarity", "SpecificCharacter"))

  chars$PitayaID <- clean_text(chars$PitayaID)
  chars$OfficialName <- clean_text(chars$OfficialName)
  chars$NickName <- clean_text(chars$NickName)
  chars$Attribute <- clean_text(chars$Attribute)
  chars$Value <- suppressWarnings(as.numeric(chars$Value))
  buffs$Attribute <- clean_text(buffs$Attribute)
  buffs$BattleMode <- normalise_mode(buffs$BattleMode)
  buffs$BuffDirection <- suppressWarnings(as.numeric(buffs$BuffDirection))
  relations$MainCharacter <- clean_text(relations$MainCharacter)
  relations$TargetCharacter <- clean_text(relations$TargetCharacter)
  relations$Relationship <- tolower(clean_text(relations$Relationship))
  relations$MainCharacterLine <- clean_text(relations$MainCharacterLine)
  relations$TargetCharacterLine <- clean_text(relations$TargetCharacterLine)
  tools_data$Tool <- clean_text(tools_data$Tool)
  tools_data$EffectTarget <- clean_text(tools_data$EffectTarget)
  tools_data$EffectDirection <- suppressWarnings(as.numeric(tools_data$EffectDirection))
  tools_data$Cost <- suppressWarnings(as.numeric(tools_data$Cost))
  tools_data$Rarity <- suppressWarnings(as.numeric(tools_data$Rarity))
  tools_data$SpecificCharacter <- clean_text(tools_data$SpecificCharacter)

  if (anyNA(chars$OfficialName) || anyNA(chars$Attribute) || anyNA(chars$Value)) {
    stop("CharacterXAttribute has blank names/attributes or invalid Value entries.")
  }
  if (any(!chars$Attribute %in% ATTRIBUTES) || any(chars$Value < 1 | chars$Value > 10)) {
    stop("Character attributes must be the nine listed attributes, with Value from 1 to 10.")
  }
  if (anyDuplicated(paste(chars$OfficialName, chars$Attribute, sep = "\r"))) {
    stop("CharacterXAttribute must contain one row per character and attribute.")
  }
  if (any(table(chars$OfficialName, chars$Attribute) != 1)) {
    stop("Every character needs exactly one row for each of the nine attributes.")
  }
  if (length(setdiff(ATTRIBUTES, unique(chars$Attribute)))) {
    stop("CharacterXAttribute is missing one or more of the nine attributes.")
  }
  if (anyNA(buffs$Attribute) || anyNA(buffs$BattleMode) || anyNA(buffs$BuffDirection) ||
      any(!buffs$Attribute %in% ATTRIBUTES) || any(!buffs$BattleMode %in% MODES) ||
      any(!buffs$BuffDirection %in% c(-1, 0, 1))) {
    stop("ModeXBuff contains a blank or invalid attribute, mode, or buff direction.")
  }
  if (anyNA(tools_data$Tool) || any(!tools_data$EffectTarget %in% ATTRIBUTES) ||
      any(!tools_data$EffectDirection %in% c(-1, 1)) ||
      any(!is.finite(tools_data$Cost) | tools_data$Cost < 1 | tools_data$Cost > 10) ||
      any(!is.finite(tools_data$Rarity) | tools_data$Rarity < 1 | tools_data$Rarity > 10)) {
    stop("Tool table has a blank or invalid tool, target, direction, cost, or rarity.")
  }
  if (any(!relations$Relationship %in% c("rival", "friend"))) {
    stop("Relationship must contain Rival or Friend.")
  }
  list(chars = chars, buffs = buffs, relations = relations, tools = tools_data)
}

stats_for <- function(name, chars) {
  x <- chars[chars$OfficialName == name, , drop = FALSE]
  setNames(x$Value, x$Attribute)
}

roll_coins <- function(rich_value) {
  # Noise is uniform from 0 to 1.5; budgets are continuous and capped at 10.
  max(0, min(10, 5 + (rich_value - 5.5) * 1.1 + runif(1, 0, 1.5)))
}

tool_draw_for <- function(name, stats, tool_table) {
  attempts <- vector("list", 2)
  purchased <- integer()
  for (slot in seq_len(2)) {
    coins <- roll_coins(unname(stats[["Rich"]]))
    eligible <- which(tool_table$EffectTarget != "Rich")
    if (!length(eligible)) {
      attempts[[slot]] <- list(outcome = "miss")
      next
    }
    specific <- !is.na(tool_table$SpecificCharacter[eligible]) &
      tool_table$SpecificCharacter[eligible] == name
    weights <- (11 - tool_table$Rarity[eligible]) * ifelse(specific, SPECIFIC_TOOL_WEIGHT, 1)
    idx <- eligible[sample.int(length(eligible), 1, prob = weights)]
    is_specific <- !is.na(tool_table$SpecificCharacter[idx]) &&
      tool_table$SpecificCharacter[idx] == name
    chance <- 0.5 * (11 - tool_table$Rarity[idx]) / 10
    if (is_specific) chance <- min(1, chance * 2)
    if (runif(1) >= chance) {
      attempts[[slot]] <- list(outcome = "miss")
    } else if (coins < tool_table$Cost[idx]) {
      attempts[[slot]] <- list(outcome = "poor", tool_index = idx,
                               coins = coins, cost = tool_table$Cost[idx])
    } else {
      attempts[[slot]] <- list(outcome = "bought", tool_index = idx,
                               coins = coins, cost = tool_table$Cost[idx])
      purchased <- c(purchased, idx)
    }
  }
  list(attempts = attempts, purchased = purchased)
}

relationship_for <- function(a, b, relations) {
  forward <- which(relations$MainCharacter == a & relations$TargetCharacter == b)
  reverse <- which(relations$MainCharacter == b & relations$TargetCharacter == a)
  idx <- if (length(forward)) forward[[1]] else if (length(reverse)) reverse[[1]] else integer()
  if (!length(idx)) return(list(type = NA_character_, line1 = NA_character_, line2 = NA_character_))
  row <- relations[idx, , drop = FALSE]
  if (row$MainCharacter[[1]] == a) {
    list(type = row$Relationship[[1]], line1 = row$MainCharacterLine[[1]],
         line2 = row$TargetCharacterLine[[1]])
  } else {
    list(type = row$Relationship[[1]], line1 = row$TargetCharacterLine[[1]],
         line2 = row$MainCharacterLine[[1]])
  }
}

score_character <- function(name, chars, buffs, active_modes, tool_draw, tool_table) {
  effective <- stats_for(name, chars)[ATTRIBUTES]
  mode_touched <- character()
  for (mode in active_modes) {
    rows <- buffs[buffs$BattleMode == mode & buffs$BuffDirection != 0, , drop = FALSE]
    for (i in seq_len(nrow(rows))) {
      attr <- rows$Attribute[[i]]
      if (attr == "Rich") next
      mode_touched <- union(mode_touched, attr)
      effective[[attr]] <- effective[[attr]] + rows$BuffDirection[[i]] * runif(1, 0, 1)
    }
  }
  for (idx in tool_draw$purchased) {
    row <- tool_table[idx, , drop = FALSE]
    attr <- row$EffectTarget[[1]]
    if (attr == "Rich") next
    specific <- !is.na(row$SpecificCharacter[[1]]) && row$SpecificCharacter[[1]] == name
    multiplier <- if (specific) 1.5 else 1
    effective[[attr]] <- effective[[attr]] +
      row$EffectDirection[[1]] * runif(1, 0, 1) * multiplier
  }
  effective <- setNames(pmax(1, pmin(10, unname(effective[ATTRIBUTES]))), ATTRIBUTES)
  weights <- setNames(rep(1, length(ATTRIBUTES)), ATTRIBUTES)
  weights[mode_touched] <- 2
  average <- sum(effective[ATTRIBUTES] * weights[ATTRIBUTES]) / sum(weights)
  average * 10 + runif(1, -LUCK_RANGE, LUCK_RANGE)
}

relationship_adjust <- function(s1, s2, type) {
  factor <- 1
  if (!is.na(type) && runif(1) < RELATIONSHIP_ADJUSTMENT_PROBABILITY) {
    factor <- if (type == "friend") runif(1, 0.4, 0.8) else runif(1, 1.2, 1.6)
  }
  midpoint <- (s1 + s2) / 2
  half_gap <- (s1 - s2) / 2 * factor
  list(scores = c(midpoint + half_gap, midpoint - half_gap), factor = factor)
}

image_url <- function(folder, key, extension) {
  dir <- file.path(ASSET_DIR, folder)
  if (!dir.exists(dir) || is.na(key) || !nzchar(key)) return(NULL)
  files <- list.files(dir, full.names = FALSE)
  match <- files[tolower(tools::file_ext(files)) == tolower(extension) &
    tolower(tools::file_path_sans_ext(files)) == tolower(key)]
  if (!length(match)) return(NULL)
  paste0("pitaya-assets/", folder, "/", utils::URLencode(match[[1]], reserved = TRUE))
}

simulate_competition <- function(data, prior_n) {
  names <- unique(data$chars$OfficialName)
  if (length(names) < 2) stop("At least two characters are needed to play.")
  pair <- sample(names, 2, replace = FALSE)
  active <- MODES[runif(length(MODES)) < MODE_SELECTION_PROBABILITY]
  if (!length(active)) active <- sample(MODES, 1)
  t1 <- tool_draw_for(pair[[1]], stats_for(pair[[1]], data$chars), data$tools)
  t2 <- tool_draw_for(pair[[2]], stats_for(pair[[2]], data$chars), data$tools)
  s1 <- score_character(pair[[1]], data$chars, data$buffs, active, t1, data$tools)
  s2 <- score_character(pair[[2]], data$chars, data$buffs, active, t2, data$tools)
  rel <- relationship_for(pair[[1]], pair[[2]], data$relations)
  adjusted <- relationship_adjust(s1, s2, rel$type)
  row <- data.frame(
    RoundIndex = prior_n %/% 7,
    CompetitionIndex = prior_n %% 7 + 1,
    Character1_OfficialName = pair[[1]],
    Character2_OfficialName = pair[[2]],
    Character1_Tool1 = if (length(t1$purchased) >= 1) data$tools$Tool[t1$purchased[1]] else NA_character_,
    Character1_Tool2 = if (length(t1$purchased) >= 2) data$tools$Tool[t1$purchased[2]] else NA_character_,
    Character2_Tool1 = if (length(t2$purchased) >= 1) data$tools$Tool[t2$purchased[1]] else NA_character_,
    Character2_Tool2 = if (length(t2$purchased) >= 2) data$tools$Tool[t2$purchased[2]] else NA_character_,
    Relationship = if (is.na(rel$type)) "None" else tools::toTitleCase(rel$type),
    RelationshipGapFactor = round(adjusted$factor, 3),
    Character1_FinalScore = round(adjusted$scores[[1]], 2),
    Character2_FinalScore = round(adjusted$scores[[2]], 2),
    stringsAsFactors = FALSE
  )
  for (mode in MODES) row[[paste0("BattleMode_", mode)]] <- as.integer(mode %in% active)
  list(pair = pair, active_modes = active, tools = list(t1, t2), relation = rel,
       scores_before_relationship = c(s1, s2), scores = adjusted$scores,
       row = row, data = data)
}

empty_results <- function() {
  out <- data.frame(RoundIndex = integer(), CompetitionIndex = integer(),
    Character1_OfficialName = character(), Character2_OfficialName = character(),
    Character1_Tool1 = character(), Character1_Tool2 = character(),
    Character2_Tool1 = character(), Character2_Tool2 = character(),
    Relationship = character(), RelationshipGapFactor = numeric(),
    Character1_FinalScore = numeric(), Character2_FinalScore = numeric(),
    stringsAsFactors = FALSE)
  for (mode in MODES) out[[paste0("BattleMode_", mode)]] <- integer()
  out
}

build_ranking <- function(results, chars) {
  if (!nrow(results)) return(data.frame())
  long <- rbind(
    data.frame(OfficialName = results$Character1_OfficialName,
               Score = results$Character1_FinalScore),
    data.frame(OfficialName = results$Character2_OfficialName,
               Score = results$Character2_FinalScore)
  )
  groups <- split(long$Score, long$OfficialName)
  ranking <- data.frame(OfficialName = names(groups),
    NickName = vapply(names(groups), function(nm) {
      v <- chars$NickName[match(nm, chars$OfficialName)]
      if (is.na(v) || !nzchar(v)) nm else v
    }, character(1)),
    CompetitionsDrawn = vapply(groups, length, integer(1)),
    AverageScore = round(vapply(groups, mean, numeric(1)), 2),
    stringsAsFactors = FALSE)
  ranking <- ranking[order(-ranking$AverageScore, ranking$NickName), , drop = FALSE]
  ranking$Rank <- rank(-ranking$AverageScore, ties.method = "min")
  ranking[, c("Rank", "NickName", "CompetitionsDrawn", "AverageScore")]
}

startup <- tryCatch(list(data = load_game_data(), error = NULL), error = function(e) {
  list(data = NULL, error = conditionMessage(e))
})

page_ui <- fluidPage(
  tags$head(tags$style(HTML(paste(c(
    "body { background:#f4f0e8; color:#262522; font-family: Georgia, serif; }",
    ".hero { background:#263b35; color:#fff7df; padding:28px 32px; border-radius:18px; margin:18px 0 24px; }",
    ".hero h1 { margin-top:0; font-size:34px; }",
    ".panel-card { background:#fffdf7; border:1px solid #ded5c4; border-radius:16px; padding:20px; margin:16px 0; box-shadow:0 4px 16px #33271112; }",
    ".fighter-row { display:flex; gap:20px; align-items:stretch; flex-wrap:wrap; }",
    ".fighter { position:relative; flex:1 1 260px; min-height:250px; background:#fff; border:1px solid #ddd2be; border-radius:14px; padding:16px; text-align:center; }",
    ".avatar-wrap { position:relative; display:inline-block; }",
    ".portrait { width:180px; height:180px; object-fit:contain; background:#f3eee3; border-radius:12px; }",
    ".tool-icons { position:absolute; top:-8px; right:-12px; display:flex; gap:4px; }",
    ".tool-icons img { width:48px; height:48px; object-fit:contain; background:#faf4e5; border:1px solid #dfd0af; border-radius:8px; padding:3px; }",
    ".bubble { background:#fff5ca; border:1px solid #e7cd75; border-radius:16px; padding:12px 16px; margin:10px 0; max-width:75%; }",
    ".bubble.left { margin-right:auto; } .bubble.right { margin-left:auto; }",
    ".status-offer { color:#4d6c37; font-weight:bold; } .status-poor { color:#9b3b37; font-weight:bold; }",
    ".status-miss { color:#9a6724; font-weight:bold; } .status-bought { color:#346b56; font-weight:bold; }",
    ".competition-banner { font-size:24px; font-weight:bold; text-align:center; color:#ad5637; padding:10px; }",
    ".btn-primary { background:#b65f3c; border-color:#b65f3c; }"
  ), collapse = "\n")))),
  div(class = "hero", h1("PitayaBall"), p("A little character showdown. Draw a pair, see what the modes and tools bring, and keep the leaderboard going.")),
  uiOutput("app_body")
)

server <- function(input, output, session) {
  state <- reactiveValues(started = FALSE, declined = FALSE, finished = FALSE,
                          results = empty_results(), current = NULL)

  play_draw <- function() {
    tryCatch({
      result <- simulate_competition(startup$data, nrow(state$results))
      state$current <- result
      state$results <- rbind(state$results, result$row)
      state$finished <- FALSE
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
  }

  observeEvent(input$play_yes, {
    if (is.null(startup$data)) return()
    state$started <- TRUE
    play_draw()
  })
  observeEvent(input$play_no, { state$declined <- TRUE })
  observeEvent(input$another_yes, { play_draw() })
  observeEvent(input$another_no, { state$finished <- TRUE })

  output$app_body <- renderUI({
    if (!is.null(startup$error)) {
      return(div(class = "panel-card", h3("Game files need attention"),
        p(startup$error),
        p("Expected layout: data/ with CharacterXAttribute, ModeXBuff, Relationship, and ToolXEffect Excel workbooks; assesst/Character with ID-named JPGs; assesst/Tool with Tool-named PNGs.")))
    }
    if (state$declined) return(div(class = "panel-card", h2("Have a good day!")))
    if (!state$started) {
      return(div(class = "panel-card", h2("Ready to play?"),
        p("Would you like to start PitayaBall?"),
        actionButton("play_yes", "Yes, let's play", class = "btn-primary"),
        actionButton("play_no", "No, have a good day")))
    }
    tagList(
      if (!is.null(state$current)) competition_ui(state$current),
      div(class = "panel-card", h3(if (state$finished) "Final results" else "Results so far"),
          tableOutput("all_results"),
          downloadButton("download_results", "Download results as CSV")),
      div(class = "panel-card", h3(if (state$finished) "Final ranking" else "Ranking so far"),
          tableOutput("ranking")),
      if (!state$finished) div(class = "panel-card", h3("Another Draw?"),
        actionButton("another_yes", "Yes, draw again", class = "btn-primary"),
        actionButton("another_no", "No, finish"))
    )
  })

  output$all_results <- renderTable({
    req(state$started, nrow(state$results) > 0)
    state$results
  }, striped = TRUE, bordered = TRUE, hover = TRUE, spacing = "s", digits = 2)

  output$ranking <- renderTable({
    req(state$started, nrow(state$results) > 0)
    build_ranking(state$results, startup$data$chars)
  }, striped = TRUE, bordered = TRUE, hover = TRUE, spacing = "s", digits = 2)

  output$download_results <- downloadHandler(
    filename = function() paste0("PitayaBall_results_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) utils::write.csv(state$results, file, row.names = FALSE, na = "")
  )

  competition_ui <- function(draw) {
    chars <- draw$data$chars
    names <- draw$pair
    ids <- vapply(names, function(nm) chars$PitayaID[match(nm, chars$OfficialName)], character(1))
    nicknames <- vapply(names, function(nm) {
      x <- chars$NickName[match(nm, chars$OfficialName)]
      if (is.na(x) || !nzchar(x)) nm else x
    }, character(1))
    tool_icons <- lapply(seq_along(names), function(i) {
      chosen <- draw$tools[[i]]$purchased
      if (!length(chosen)) return(NULL)
      lapply(chosen, function(idx) {
        tool_name <- draw$data$tools$Tool[[idx]]
        src <- image_url("Tool", tool_name, "png")
        if (is.null(src)) tags$span(title = tool_name, tool_name) else
          tags$img(src = src, title = tool_name, alt = tool_name)
      })
    })
    portraits <- lapply(seq_along(names), function(i) {
      src <- image_url("Character", ids[[i]], "jpg")
      if (is.null(src)) tags$div(class = "portrait", tags$h2(substr(nicknames[[i]], 1, 2))) else
        tags$img(src = src, class = "portrait", alt = nicknames[[i]])
    })
    fighter_cards <- lapply(seq_along(names), function(i) {
      div(class = "fighter",
        div(class = "avatar-wrap", portraits[[i]], div(class = "tool-icons", tool_icons[[i]])),
        h3(nicknames[[i]]), p(names[[i]]))
    })
    tool_results <- lapply(seq_along(names), function(i) {
      events <- draw$tools[[i]]$attempts
      event_ui <- tagList(lapply(seq_along(events), function(k) {
          ev <- events[[k]]
          if (identical(ev$outcome, "miss")) {
            return(tags$p(class = "status-miss", paste0("Tool draw ", k, ": oops, bad luck")))
          }
          tool_name <- draw$data$tools$Tool[[ev$tool_index]]
          if (identical(ev$outcome, "bought")) {
            tags$div(tags$p(class = "status-offer", paste0("Tool draw ", k, ": here's little something for you to purchase!")),
              tags$p(paste0(tool_name, " — cost ", ev$cost, "; coins drawn: ", round(ev$coins, 2))),
              tags$p(class = "status-bought", "wow! look at you~"))
          } else {
            tags$div(tags$p(class = "status-offer", paste0("Tool draw ", k, ": here's little something for you to purchase!")),
              tags$p(paste0(tool_name, " — cost ", ev$cost, "; coins drawn: ", round(ev$coins, 2))),
              tags$p(class = "status-poor", "oh~ so poor"))
          }
        }))
      div(class = "panel-card", h4(nicknames[[i]]), event_ui)
    })
    conversation <- NULL
    if (!is.na(draw$relation$type)) {
      lines <- list(draw$relation$line1, draw$relation$line2)
      if (any(!is.na(unlist(lines)))) {
        conversation <- div(class = "panel-card", h4("A word between rivals/friends"),
          if (!is.na(lines[[1]]) && nzchar(lines[[1]])) div(class = "bubble left", strong(nicknames[[1]], ": "), lines[[1]]),
          if (!is.na(lines[[2]]) && nzchar(lines[[2]])) div(class = "bubble right", strong(nicknames[[2]], ": "), lines[[2]]))
      }
    }
    tagList(
      div(class = "panel-card", h2("This competition"),
        div(class = "fighter-row", fighter_cards)),
      conversation,
      div(class = "panel-card", h3("Battle modes"), tableOutput("current_modes")),
      div(class = "panel-card", h3("Tool draws"), tool_results),
      div(class = "competition-banner", "competition begins!"),
      div(class = "panel-card", h3("Competition result"), tableOutput("current_scores"))
    )
  }

  output$current_modes <- renderTable({
    req(state$current)
    data.frame(Mode = MODES, Active = ifelse(MODES %in% state$current$active_modes, "On", "Off"))
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$current_scores <- renderTable({
    req(state$current)
    draw <- state$current
    data.frame(Character = draw$pair,
      Score = round(draw$scores, 2),
      stringsAsFactors = FALSE)
  }, striped = TRUE, bordered = TRUE, spacing = "s")
}

shinyApp(ui = page_ui, server = server)
