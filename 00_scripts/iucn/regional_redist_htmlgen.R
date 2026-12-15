  library(readr)
  library(dplyr)
  library(glue)
  library(webshot2)
  
  source("00_scripts/iucn/config_iucn.R")
  resultspath <- "01_analyses_full/results"
  
  # Read CSV
  species <- read_csv(nrloutputfile, show_col_types = FALSE,
           col_types = cols(.default = col_character()))
#  species <- read_csv(nrloutputfile)
  
  na_blank <- function(x) {
    ifelse(is.na(x) | x == "", "", x)
  }
  # Combine IUCN criteria in the required format
  combine_criteria_old <- function(sp) {
    criteria_out <- c()
    
    for (crit in c("A","B","C","D")) {
      
      crit_level  <- sp[[paste0("Criteria", crit, "_Category")]]
      crit_string <- sp[[paste0("Criteria", crit, "_String")]]
      
      if (!is.na(crit_level) && nzchar(crit_level) &&
          !is.na(crit_string) && nzchar(crit_string)) {
        
        # split on "+"
        parts <- unlist(strsplit(crit_string, "\\+"))
        parts <- trimws(parts)
        
        if (length(parts) > 1) {
          first <- parts[1]
          
          # remove only leading "B" (or A/C/D depending on crit)
          rest <- sub(paste0("^", crit), "", parts[-1])
          
          combined <- paste0(first, "+", paste(rest, collapse = "+"))
        } else {
          combined <- parts
        }
        
        criteria_out <- c(criteria_out, paste0(crit_level, " ", combined))
      }
    }
    
    if (length(criteria_out) == 0) return(NA_character_)
    
    paste(criteria_out, collapse = "; ")
  }
  
  combine_criteria <- function(sp) {
    
    criteria_out <- list()
    
    for (crit in c("A", "B", "C", "D")) {
      
      crit_level  <- sp[[paste0("Criteria", crit, "_Category")]]
      crit_string <- sp[[paste0("Criteria", crit, "_String")]]
      
      # Make sure both values are single, non-empty values
      if (length(crit_level) == 0 || length(crit_string) == 0) {
        next
      }
      
      crit_level  <- as.character(crit_level[1])
      crit_string <- as.character(crit_string[1])
      
      if (is.na(crit_level) || is.na(crit_string) ||
          !nzchar(trimws(crit_level)) ||
          !nzchar(trimws(crit_string))) {
        next
      }
      
      # Split criterion string on "+"
      parts <- unlist(strsplit(crit_string, "\\+"))
      parts <- trimws(parts)
      
      # Remove any empty parts
      parts <- parts[nzchar(parts)]
      
      if (length(parts) == 0) {
        next
      }
      
      if (length(parts) > 1) {
        
        first <- parts[1]
        
        # Remove only the leading criterion letter
        # from subsequent components
        rest <- sub(
          paste0("^", crit),
          "",
          parts[-1]
        )
        
        rest <- trimws(rest)
        rest <- rest[nzchar(rest)]
        
        if (length(rest) > 0) {
          combined <- paste0(
            first,
            "+",
            paste(rest, collapse = "+")
          )
        } else {
          combined <- first
        }
        
      } else {
        combined <- parts[1]
      }
      
      # Final safety check
      if (is.na(combined) || !nzchar(combined)) {
        next
      }
      
      criteria_out[[crit]] <- list(
        criterion = crit,
        category  = crit_level,
        string    = combined
      )
    }
    
    # Nothing usable
    if (length(criteria_out) == 0) {
      return(NA_character_)
    }
    
    # Category strength: CR > EN > VU > NT
    category_rank <- c(
      "CR" = 1,
      "EN" = 2,
      "VU" = 3,
      "NT" = 4
    )
    
    # Keep only categories that have a defined rank
    valid <- vapply(
      criteria_out,
      function(x) x$category %in% names(category_rank),
      logical(1)
    )
    
    criteria_out <- criteria_out[valid]
    
    if (length(criteria_out) == 0) {
      return(NA_character_)
    }
    
    # Sort by category strength
    criteria_out <- criteria_out[
      order(
        vapply(
          criteria_out,
          function(x) category_rank[x$category],
          numeric(1)
        )
      )
    ]
    
    strongest_category <- criteria_out[[1]]$category
    
    # All criteria belonging to the strongest category
    strongest <- criteria_out[
      vapply(
        criteria_out,
        function(x) x$category == strongest_category,
        logical(1)
      )
    ]
    
    # All weaker categories
    weaker <- criteria_out[
      vapply(
        criteria_out,
        function(x) category_rank[x$category] >
          category_rank[strongest_category],
        logical(1)
      )
    ]
    

    # --------------------------------------------------
    # Combine criteria within the strongest category
    # --------------------------------------------------
    
    strongest_parts <- vapply(
      strongest,
      function(x) x$string,
      character(1)
    )
    
    # Sort in IUCN order: A → B → C → D,
    # then by criterion number within each criterion
    criterion_letter <- substr(strongest_parts, 1, 1)
    
    criterion_number <- suppressWarnings(
      as.numeric(sub("^[A-D]([1-4]).*$", "\\1", strongest_parts))
    )
    
    criterion_number[is.na(criterion_number)] <- 99
    
    strongest_parts <- strongest_parts[
      order(
        match(criterion_letter, c("A", "B", "C", "D")),
        criterion_number
      )
    ]
    
    main_string <- strongest_parts[1]
    main_criterion <- substr(strongest_parts[1], 1, 1)
    
    if (length(strongest_parts) > 1) {
      
      for (x in strongest_parts[-1]) {
        
        x <- trimws(x)
        x_criterion <- substr(x, 1, 1)
        
        if (x_criterion == main_criterion) {
          # Same criterion: drop repeated letter and use +
          x <- sub("^[A-D]", "", x)
          main_string <- paste0(main_string, "+", x)

        } else {
          # Different criterion: retain letter and use ; 
          main_string <- paste0(main_string, "; ", x)
        }
      }
    }
    
    strongest_output <- paste0(
      strongest_category,
      " ",
      main_string
    )
    
    # --------------------------------------------------
    # Add weaker categories in brackets
    # --------------------------------------------------
    
    if (length(weaker) == 0) {
      return(strongest_output)
    }
    
    weaker_output <- vapply(
      weaker,
      function(x) {
        
        parts <- unlist(strsplit(x$string, "\\+"))
        parts <- trimws(parts)
        
        # Sort in IUCN order: A → B → C → D,
        # then by criterion number within each criterion
        criterion_letter <- substr(parts, 1, 1)
        
        criterion_number <- suppressWarnings(
          as.numeric(sub("^[A-D]([1-4]).*$", "\\1", parts))
        )
        
        criterion_number[is.na(criterion_number)] <- 99
        
        parts <- parts[
          order(
            match(criterion_letter, c("A", "B", "C", "D")),
            criterion_number
          )
        ]
        
        combined <- parts[1]
        main_criterion <- substr(parts[1], 1, 1)
        
        if (length(parts) > 1) {
          
          for (part in parts[-1]) {
            
            part <- trimws(part)
            part_criterion <- substr(part, 1, 1)
            
            if (part_criterion == main_criterion) {
              # Same criterion: drop repeated letter and use +
              part <- sub("^[A-D]", "", part)
              combined <- paste0(combined, "+", part)

            } else {
              # Different criterion: retain letter and use ; 
              combined <- paste0(combined, "; ", part)
            }
          }
        }
        
        paste0(
          x$category,
          " ",
          combined
        )
      },
      character(1)
    )
    
    paste0(
      strongest_output,
      " (also met ",
      paste(weaker_output, collapse = "; "),
      ")"
    )
}
  
  # Generate HTML for a species
  generate_html_pretty <- function(sp) {
    
    html_lines <- c(
      
      "<!DOCTYPE html>",
      "<html lang='en'>",
      "<head>",
      "  <meta charset='UTF-8'>",
      "  <meta name='viewport' content='width=device-width, initial-scale=1.0'>",
      glue("  <title>{sp$EnglishName} Card</title>"),
      "  <link href='https://fonts.googleapis.com/css2?family=Gandhi+Sans:wght@400;600&display=swap' rel='stylesheet'>",
      
      "  <style>",
      "    body { font-family: 'Gandhi Sans', 'Palatino Linotype', serif; background-color: #f4ece9; padding: 20px; color: #2c2c2c; }",
      "    .card { background-color: #fffaf7; border-radius: 12px; box-shadow: 0 4px 10px rgba(0,0,0,0.08); padding: 20px; max-width: 900px; margin: auto; border: 1px solid #d1bab5; }",
      "    .top-bar { background-color: #e15b3a; height: 48px; width: 100%; border-radius: 8px 8px 0 0; margin-bottom: 15px; position: relative; }",
      "    .species-header { position: absolute; top: 50%; transform: translateY(-50%); left: 24px; color: white; font-size: 22px; font-weight: 600; letter-spacing: 0.5px; }",
      "    .species-header i { color: #f4ece9; font-weight: 400; }",
      "    .columns { display: grid; grid-template-columns: 1fr 1fr; gap: 10px 30px; }",
      "    .value.redlist-highlight { color: blue; font-weight: bold; }",
      "    .section-title { font-weight: 600; margin-top: 15px; border-bottom: 2px solid #99566a; padding-bottom: 3px; color: #333; display: flex; justify-content: space-between; align-items: center; }",
      "    .criteria-label { font-weight: 600; font-size: 14px; color: #99566a; }",
      "    .data-row { display: flex; justify-content: space-between; border-radius: 6px; padding: 4px 8px; }",
      "    .data-row:nth-child(even) { background-color: #f4ece9; }",
      "    .iucn-value { text-align: right; }",
      "    .label { font-weight: 400; color: #2f4f4f; }",
      "    .value { color: #333; }",
      "    .global-value { color: #2f7f73; font-weight: 600; }",
      "    table { width: 100%; border-collapse: collapse; margin-top: 5px; border: 1px solid #e2d4d0; }",
      "    th, td { border: 1px solid #e2d4d0; text-align: center; padding: 6px 8px; }",
      "    th { background-color: #e3f0e8; font-weight: 600; color: #2f4f4f; }",
      "    td:first-child { text-align: left; }",
      "    tr:nth-child(even) { background-color: #f9f6f4; }",
      "    a { color: #34916e; text-decoration: none; font-weight: 600; }",
      "    a:hover { text-decoration: underline; }",
      "    /* Force center alignment for SoIB table */",
      "    .soib-table td, .soib-table th { text-align: center !important; }",
      "  </style>",
      
      "</head>",
      "<body>",
      "  <div class='card'>",
      "    <div class='top-bar'>",
      glue("      <div class='species-header'>{sp$EnglishName} <i>{sp$ScientificName}</i></div>"),
      "    </div>",
      
      # ========================================================
      # TWO-COLUMN LAYOUT
      # ========================================================
      
      "    <div class='columns'>",
      
      # ========================================================
      # LEFT COLUMN
      # ========================================================
      
      "      <div>",
      
      # --------------------------------------------------------
      # REDLIST
      # --------------------------------------------------------
      
      "        <div class='section-title'>RedList</div>",
      glue("        <div class='data-row'><span class='label'>National (Default):</span> <span class='value redlist-highlight'>{sp$RegionalRedlist}</span></div>"),
      glue("        <div class='data-row'><span class='label'>National (Adjusted):</span> <span class='value'>{sp$AdjustedRegionalRedlist}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Global (BirdLife):</span> <span class='value'><a href='{sp$GlobalRedlistURL}' target='_blank'>{sp$GlobalRedlist}</a></span></div>"),
      glue("        <div class='data-row'><span class='label'>Migratory Status (within India):</span> <span class='value'>{sp$MigratoryStatusIndia}</span></div>"),
      
      # --------------------------------------------------------
      # IUCN CRITERIA
      # --------------------------------------------------------
      
      "        <div class='section-title'>IUCN Criteria Met</div>",
      glue("        <div class='data-row'><span>National:</span><span class='iucn-value'>{combine_criteria(sp)}</span></div>"),
      glue("        <div class='data-row'><span>Global (BirdLife):</span><span class='iucn-value'>{sp$GlobalCriteriaString}</span></div>"),
      
      # --------------------------------------------------------
      # RANGE SIZE
      # --------------------------------------------------------
      
      "        <div class='section-title'>Range Size (sq. km.) <span class='criteria-label'>Criteria B</span></div>",
      glue("        <div class='data-row'><span class='label'>Extent of Occurrence (EOO):</span> <span class='value'>{sp$EOO} {na_blank(sp$MaxEOO)}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Area of Occupancy (AOO):</span> <span class='value'>{sp$MinAOO} {na_blank(sp$MaxAOO)}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Decline in EOO (%):</span> <span class='value'>{sp$DeclineEOO}</span></div>"),
      glue("        <div class='data-row'><span class='label'>EOO Change Year Band:</span> <span class='value'>{sp$EOOYearBandChange}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Global EOO (BirdLife):</span> <span class='global-value'>{sp$GlobalEOO}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Global AOO (BirdLife):</span> <span class='global-value'>{sp$GlobalAOO}</span></div>"),
      glue("        <div class='data-row'><span class='label'>% of Global Range (BirdLife):</span> <span class='value'>{sp$GlobalRangePercent}</span></div>"),
      glue("        <div class='data-row'><span class='label'>No. of Locations:</span> <span class='value'>{ifelse(is.na(sp$Locations), 'NA', ifelse(!is.na(sp$MinLocations) & !is.na(sp$MaxLocations), paste0(sp$Locations, ' (', sp$MinLocations, '–', sp$MaxLocations, ')'), sp$Locations))}</span></div>"),
      glue("        <div class='data-row'><span class='label'>No. of Subspecies (Synopsis):</span> <span class='value'>{sp$Subspecies}</span></div>"),
      
      # --------------------------------------------------------
      # STATE OF INDIA'S BIRDS
      # --------------------------------------------------------
      
      "        <div class='section-title'>State of India's Birds 2023</div>",
      "        <table class='soib-table'>",
      "          <tr><th>Priority</th><th>Long-term Change</th><th>Current Annual Trend</th></tr>",
      "          <tr>",
      glue("            <td>{sp$SoIBPriority}</td>"),
      glue("            <td>{sp$LTC}</td>"),
      glue("            <td>{sp$CAT}</td>"),
      "          </tr>",
      "        </table>",
      
      
      "      </div>",
      
      # ========================================================
      # RIGHT COLUMN
      # ========================================================
      
      "      <div>",
      
      # --------------------------------------------------------
      # POPULATION DECLINE — CRITERIA C
      # --------------------------------------------------------
      
      glue("        <div class='section-title'>Continuing Population Decline {ifelse(is.na(sp$Decline3GEN_C1_Method), '', paste0('(', sp$Decline3GEN_C1_Method, ')'))} <span class='criteria-label'>Criteria A & C1</span></div>"),
      "        <table>",
      "          <tr><th style='text-align:left;'>Generations</th><th>1</th><th>2</th><th>3</th></tr>",
      "          <tr><th style='text-align:left;'>Decline %</th>",
      glue("            <td>{sp$Decline1GEN}</td>"),
      glue("            <td>{sp$Decline2GEN}</td>"),
      glue("            <td>{sp$Decline3GEN_C}</td>"),
      "          </tr>",
      "          <tr><th style='text-align:left;'>No. of Years</th>",
      glue("            <td>{sp$Years1GEN}</td>"),
      glue("            <td>{sp$Years2GEN}</td>"),
      glue("            <td>{sp$Years3GEN}</td>"),
      "          </tr>",
      "        </table>",      
      glue("        <div class='data-row'><span class='label'>Actual Trend (%):</span> <span class='value'>{sp$ActualDeclinePercentage_C1} {na_blank(sp$YearsActualDecline_C1)}</span></div>"),
      
      # --------------------------------------------------------
      # POPULATION DECLINE — CRITERIA A
      # --------------------------------------------------------
      
      "        <div class='section-title'>Population Decline (Inferred, or better) <span class='criteria-label'>Criteria A & C2</span></div>",
      "        <table>",
      "          <tr><th style='text-align:left;'>Decline (3 generations)</th><th>Upper CI</th><th>Mean</th><th>Lower CI</th></tr>",
      "          <tr>",
      "            <td>Projected Decline %</td>",
      glue("            <td>{sp$Decline3GEN_A}</td>"),
      glue("            <td>{sp$Decline3GEN_A_Mean}</td>"),
      glue("            <td>{sp$Decline3GEN_A_Lci}</td>"),
      "          </tr>",
      "        </table>",
      
      # --------------------------------------------------------
      # POPULATION TREND / CONTINUING DECLINE
      # --------------------------------------------------------
      
      glue("        <div class='data-row'><span class='label'>Generation Length (BirdLife):</span> <span class='value'>{sp$GenerationLength}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Actual Trend (%):</span> <span class='value'>{sp$ActualDeclinePercentage} {na_blank(sp$YearsActualDecline)}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Global Population Trend (BirdLife):</span> <span class='global-value'>{sp$GlobalPopulationTrend}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Continuing Decline (National):</span> <span class='value'>{sp$ContinuingDecline}</span></div>"),
      
      # --------------------------------------------------------
      # POPULATION
      # --------------------------------------------------------
      
      "        <div class='section-title'>Population (Mature Individuals) <span class='criteria-label'>Criteria C & D</span></div>",
      glue("        <div class='data-row'><span class='label'>National Population:</span> <span class='value'>{sp$TotalLikelyPop} {na_blank(sp$TotalMaxPop)}</span></div>"),
      glue("        <div class='data-row'><span class='label'>Global Population (BirdLife):</span> <span class='value'>{sp$GlobalPopulation}</span></div>"),
      glue("        <div class='data-row'><span class='label'>1% biogeographic population (Wetlands Intl.):</span> <span class='value'>{sp$BiogPop1Percent}</span></div>"),
      
      # --------------------------------------------------------
      # CONVENTIONS & LEGAL
      # --------------------------------------------------------
      
      "        <div class='section-title'>Conventions & Legal</div>",
      glue("        <div class='data-row'><span class='label'>CMS:</span> <span class='value'>{sp$CMS}</span></div>"),
      glue("        <div class='data-row'><span class='label'>CITES:</span> <span class='value'>{sp$CITES}</span></div>"),
      glue("        <div class='data-row'><span class='label'>WLPA Schedule:</span> <span class='value'>{sp$Schedule}</span></div>"),
      
      
      "      </div>",
      
      # ========================================================
      # CLOSE CARD / DOCUMENT
      # ========================================================
      
      "    </div>",
      "  </div>",
      "</body>",
      "</html>"
    )
    
    html_lines
  }

  # Generate HTML for each species
  #for(i in 1:nrow(species)) {
  #  html_content <- generate_html_pretty(species[i, ])
  #  file_name <- paste0(gsub(" ", "_", species$EnglishName[i]), ".html")
  #  file_name <- paste0(redlist_home_dir,"outputs\\",file_name)
  #  writeLines(html_content, con = file_name)
  #}
  
  filter_species <- c(
    "Ashambu Laughingthrush",
    "Banasura Laughingthrush",
    "Bank Myna",
    "Black-tailed Godwit",
    "Black-winged Kite",
    "Bugun Liocichla",
    "Common Babbler",
    "Common Kestrel",
    "Garganey",
    "Great Indian Bustard",
    "Himalayan Quail",
    "House Crow",
    "House Sparrow",
    "Indian Courser",
    "Indian Roller",
    "Indian Vulture",
    "Jerdon's Courser",
    "Large-billed Crow",
    "Lesser Florican",
    "Manipur Bush-Quail",
    "Mount Victoria Babax",
    "Narcondam Hornbill",
    "Nilgiri Laughingthrush",
    "Northern Pintail",
    "Siberian Crane",
    "Slender-billed Vulture",
    "White-bellied Heron",
    "White-eyed Buzzard",
    "White-rumped Vulture",
    "Yunnan Nuthatch",
    "Pink-headed Duck",
    "White-winged Wood-Duck",
    "Baer's Pochard",
    "Bengal Florican",
    "Masked Finfoot",
    "Sociable Lapwing",
    "Finn's Baya",
    "Red-headed Vulture",
    "Yellow-breasted Bunting",
    "Green Peafowl"
  )

  filter_species <- c(
    "Western Tragopan",
    "Andaman Teal",
    "Nicobar Megapode",
    "Chestnut-breasted Partridge",
    "Western Tragopan",
    "Blyth's Tragopan",
    "Cheer Pheasant",
    "Swamp Francolin",
    "Pale-capped Pigeon",
    "Andaman Wood-Pigeon",
    "Andaman Green-Pigeon",
    "Nicobar Imperial-Pigeon",
    "Dark-rumped Swift",
    "Sarus Crane",
    "Great Thick-knee",
    "River Lapwing"
  )
  
  # Pending species
  filter_species <- c(
    'House Crow',
    "Large-billed Crow",
    "Nicobar Serpent-Eagle",
    "Green Munia" )    
  
  filter_species <- c(
    "Curlew Sandpiper",
    "Black-necked Crane",
    "Great Knot",
    "Broad-billed Sandpiper",
    "Marbled Duck",
    "Eurasian Oystercatcher",
    "Malabar Pied Hornbill",
    "Malabar Grey Hornbill",
    "Black-capped Kingfisher",
    "Grey Plover",
    "Sociable Lapwing",
    "Asian Dowitcher",
    "Ruddy Turnstone",
    "White-naped Tit",
    "Great Slaty Woodpecker",
    "Greater Spotted Eagle"
    )

  filter_species <- c(
    "Great Hornbill",
    "Wreathed Hornbill",
    "Rufous-necked Hornbill",
    "Brown Hornbill",
    "Cheer Pheasant",
    "Blyth's Tragopan",
    "Asian Houbara",
    "Brown-winged Kingfisher"
    )
   
  filter_species <- c(
    "Bar-headed Goose",
    "Demoiselle Crane",
    "Dark-rumped Swift",
    "Osprey",
    "Eurasian Spoonbill",
    "Swinhoe's Storm-Petrel",
    "Green Imperial-Pigeon",
    "Chestnut-breasted Partridge",
    "Short-toed Snake-Eagle",
    "Bonelli's Eagle",
    "Andaman Treepie",
    "Grey-crowned Prinia"
  )
  
  filter_species <- c(
    "Andaman Wood-Pigeon",
    "Andaman Woodpecker",
    "Andaman Cuckooshrike",
    "Chestnut-backed Laughingthrush",
    "Beautiful Nuthatch",
    "Nicobar Jungle Flycatcher"
  )
  
  filter_species <- c(
    "Chinese Vivid Niltava",
    "Large Blue Flycatcher",
    "Kashmir Flycatcher"
  )  
  
  filter_species <- c(
    "Gadwall",
    "Falcated Duck",
    "Eurasian Wigeon",
    "Tufted Duck",
    "Blood Pheasant",
    "Temminck's Tragopan",
    "Grey Peacock-Pheasant",
    "Ashy Wood-Pigeon",
    "Andaman Cuckoo-Dove",
    "Andaman Crake",
    "Black-tailed Crake",
    "Solitary Snipe",
    "Common Greenshank",
    "Crab-Plover",
    "Black Stork",
    "White Stork",
    "Black-necked Stork",
    "Little Bittern",
    "Legge's Hawk-Eagle",
    "Chinese Sparrowhawk",
    "Western Marsh Harrier",
    "White-tailed Eagle",
    "Andaman Barn Owl",
    "Stripe-breasted Woodpecker",
    "Great Spotted Woodpecker",
    "Oriental Hobby",
    "Blue Pitta",
    "Pied Triller",
    "Indian Bushlark",
    "Tibetan Lark",
    "Cachar Bulbul",
    "Great Parrotbill",
    "Chin Hills Wren-Babbler",
    "Brown-capped Laughingthrush",
    "Hume's Treecreeper",
    "Common Hill Myna",
    "Andaman Shama",
    "Ultramarine Flycatcher",
    "Van Hasselt's Sunbird",
    "Vinaceous Rosefinch",
    "Pale Rosefinch"
  )
  
  filter_species <- c(
    "Jerdon's Bushchat",
    "Long-billed Plover",
    "Swinhoe's Snipe")
  
  for(i in 1:nrow(species)) {
    
    if(!(species$EnglishName[i] %in% filter_species)) next;
    
    # Generate HTML
    html_content <- generate_html_pretty(species[i, ])
    
    # Temp HTML file (needed for screenshot)
    temp_html <- tempfile(fileext = ".html")
    writeLines(html_content, con = temp_html)
    
    # Output JPG file name
    output_file <- paste0(gsub(" ", "_", species$EnglishName[i]), ".jpg")
    output_file <- file.path(paste0(resultspath, "/outputs"), output_file)
    
    print(paste("Generating JPG for", species$EnglishName[i]))
    
    # Screenshot
    tryCatch({
      webshot2::webshot(
        temp_html,
        file = output_file,
        selector = "body",
        vwidth = 1024, #1088,
        vheight = 768, #1366,
        zoom = 2,
  #      cliprect = c(0, 0, 1024, 768), #1080, 1360),
        delay = 2  # replace with your config if needed
      )
    }, error = function(e) {
      print(paste("Card generation failed:", e$message))
    })
    # Optional: remove temp file
    unlink(temp_html)
  }
