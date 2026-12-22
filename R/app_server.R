# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Server Side Code ----
#
# Description:
#  Contains the instructions to build the application. It interfaces
#  between the global environment and the user interface.
#   1. Source reactive user interface
#   2. Define reactive values and expressions
#   3. Source event handlers
#   4. Render ui (outputs)
#   5. Reactive
#   6. ObserveEvents
#   7. Outputs
#
# Author(s): Louise Ord, Lauren Stevens, Stephanie Chen
# Date: 2019-02-02
#
# Last Modified by: Lauren Stevens
# Date: 2025-02-03
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' The application server-side
#'
#' @param input,output,session Internal parameters for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
app_server <- function(input, output, session) {

  # for shinyhelpers to work
  shinyhelper::observe_helpers(withMathJax = TRUE)

  # Countries & Continents
  rworldmap_lowres <- rworldmap::getMap(resolution = 'low')
  country_continent_df <- rworldmap_lowres@data[,c('ADMIN',
                                                   'continent',
                                                   'REGION')]
  names(country_continent_df) <- c("country.name.en", "continent", "region")

  # Update country names
  country_continent_df <- country_continent_df |>
    dplyr::mutate(country.name.en = dplyr::case_when(
      country.name.en == 'Swaziland' ~ 'Eswatini',
      country.name.en == 'Burma' ~ 'Myanmar',
      TRUE ~ country.name.en))

  demo <- golem::get_golem_options(which = 'demo')
  print(paste0('Running demo: ',demo))
  if (!demo) {
    dir_path <- golem::get_golem_options(which = 'dir_path')
    if (is.null(dir_path)) {
      data_path <- NULL
      stop('Error: `dir_path` not set. Please pass this info through
            run_app(dir_path=...).')
    } else {
      stopifnot(is.character(dir_path))
      stopifnot(nchar(dir_path)>0)
      stopifnot(dir.exists(dir_path))

      data_path <- dir_path
      print(paste0('`dir_path` is set to ',dir_path))
    }

    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    ## 3.4. Data ----
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if (!is.null(data_path)) {
      # find species by folder names in data_path
      species_names  <- list.dirs(data_path, full.names = F, recursive = F)
      # remove top dir ""
      species_names  <- species_names[species_names!=""]
      # build a vector for input
      vec_len        <- seq(1,length(species_names))
      names(vec_len) <- species_names
      species_vec    <- vec_len # alphabetical
      # species_filename <- unname(sapply(species_names,function(x) strsplit(x,'_')[[1]][1]))

      # find .tre files in paths
      file_tree   <- list.files(path = paste0(data_path, species_names),
                                pattern    = '.tre$',
                                full.names = T,
                                recursive  = F)

      if (length(file_tree) == 0) {
        stop("`dir_path` doesn't have any trees present. Make sure you are pointing
           to an appropriate folder.")
      }

      # find trait files
      file_traits <- list.files(path = paste0(data_path, species_names),
                                pattern    = '*_traits.csv$',
                                full.names = T,
                                recursive  = F)

      # find patristic distance files
      file_dist <- list.files(path = paste0(data_path, species_names),
                              pattern    = '*_patristic_distances*',
                              full.names = T,
                              recursive  = F)

      # find geo overlap files
      file_olap <- list.files(path = paste0(data_path, species_names),
                              pattern    = '*_cell_overlap*',
                              full.names = T,
                              recursive  = F)

      # find cell counts files
      file_count <- list.files(path = paste0(data_path, species_names),
                               pattern    = '*_cell_counts*',
                               full.names = T,
                               recursive  = F)

      # text file with target name
      file_target <- list.files(path = paste0(data_path, species_names),
                                pattern    = '*_default_target.txt',
                                full.names = T,
                                recursive  = F)

      # find occurrence data files
      file_occurrences <- list.files(path = paste0(data_path, species_names),
                                     pattern    = '*_occurrences.csv',
                                     full.names = T,
                                     recursive  = F)

      # find model data files
      file_sdm <- list.files(path = paste0(data_path,species_names),
                             pattern    = 'sdm',
                             recursive  = F,
                             full.names = T)
      # file_model_grd <- list.files(paste0(data_path, species_names),
      #                              pattern = '*.grd',
      #                              full.names = T,
      #                              recursive = T)
      # # print(file_model_grd)

      # use file to get default target
      targetSpecies <- c()
      # check if file exists and warn if doesn't
      for (spec in species_names) {
        if (length(grep(spec,file_target))==0) {
          print('Warning: No default target file found.
          Will use first species from tree as target.')
          targetSpecies <- c(targetSpecies,'')
        } else {
          file_spec <- file_target[grep(spec,file_target)]
          targetSpecies <- c(targetSpecies,
                             unname(unlist(fread(file_spec,header = F,sep=','))))
        }
      }

    }

    # start app with intro steps when not demo
    rintrojs::introjs(session,
                      options= list(exitOnOverlayClick = 'false',
                                    overlayOpacity = 0.25,
                                    showBullets = F,
                                    steps=intro_steps_init[2]),
                      events = list(onbeforechange = rintrojs::readCallback("switchTabs")))


  } else { # !demo

    # start app with intro steps when demo
    rintrojs::introjs(session,
                      options= list(exitOnOverlayClick = 'false',
                                    overlayOpacity = 0.25,
                                    showBullets = F,
                                    steps=intro_steps_init[1]),
                      events = list(onbeforechange = rintrojs::readCallback("switchTabs")))

  }

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 1. Source reactive user interface ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 2. Define reactive values and expressions ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  ## 2.1. Current state reactive values ----
  # These reactive values are updated through event handlers, triggering any
  # reactive expressions, render functions or event handlers that depend on
  # them to be re-executed
  vals <- reactiveValues(

    # explore
    mytree        = NULL,   # keep/update mytree when rerooted etc
    myOG          = NULL,   # out group
    treeData      = NULL,   # data from tree
    targetSpecies = NULL,   # the target species to highlight
    treeChoices   = NULL,   # list of the species in the tree
    traitNames    = NULL,   # list of trait names for dropdown
    traits        = NULL,   # selected traits for heatmap
    plotHeight    = NULL,   # dynamic height based on # of species in tree
    first_click   = TRUE,   # don't delete previous trace (root node) when first click nodes
    Nodes         = 0,      # current node
    numNodes      = 0,      # node to start on (internal node)
    totNodes      = 0,      # total nodes internal & tip
    lenNodes      = 0,      # len of tip/leaf nodes
    heatmap       = FALSE,  # show heatmap or not - controlled by update
    highlight     = FALSE,  # highlight targets in heatmap
    show_legend   = FALSE,  # show legend with heatmaps
    list_nodes    = c(),    # list of nodes for reproduction of phylogeny
    collapsed_nodes = NULL, # list of nodes to collapse

    # map
    country_list = NULL,
    country      = 'Australia',
    study_group  = NULL,
    species_map1 = NULL,
    species_map2 = NULL,

    # sdm
    model_method   = NULL,
    model_timespan = NULL,
    model_species  = NULL,
    mapModel       = NULL
  )

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Call functions for reactive ui (server-side)
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  reactive_ui(input,output,session)
  navbar_tab_phylogeny(input,output,session,species_vec)
  # https://stackoverflow.com/questions/78749269/how-to-hide-show-nav-panel-based-on-user-role
  if (exists('file_occurrences')) {
    if(length(file_occurrences)>0) {
      navbar_tab_map(input,output,session,species_vec,vals)
    }
  } else {
    if (demo) {
      navbar_tab_map(input,output,session,species_vec,vals)
    }
  }
  if (exists('file_sdm')) {
    if(length(file_sdm)>0) {
      navbar_tab_model(input,output,session,vals)
    }
  } else {
    if (demo) {
      navbar_tab_model(input,output,session,vals)
    }
  }
  navbar_tab_report(input,output,session)
  navbar_tab_home(input,output,session)

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Show/hide Map/Model tab if data available
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$nav,{
    # https://github.com/rstudio/bslib/issues/1117
    # https://stackoverflow.com/questions/78749269/how-to-hide-show-nav-panel-based-on-user-role
    if (exists('file_occurrences')) {
      if(length(file_occurrences)>0) {
        bslib::nav_show('nav','Map')
      } else {
        bslib::nav_hide('nav','Map')
      }
    } else {
      if (!demo) {
        bslib::nav_hide('nav','Map')
      }
    }
    if (exists('file_sdm')) {
      if(length(file_sdm)>0) {
        bslib::nav_show('nav','Model')
      } else {
        bslib::nav_hide('nav','Model')
      }
    } else {
      if (!demo) {
        bslib::nav_hide('nav','Model')
      }
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 3. Source event handlers ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 4. Render ui ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  output$note_demo_model <- renderUI({
    if (demo) {
      HTML(paste0("<p style='color: #E40028;'>Note: this is the demo,
            so only the target - ", targetSpecies," - is available.</p>"))
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # ui sidebar: input for heatmap traits
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$heatmap_options <- shiny::renderUI({
    print('render trait filter')
    req(traitNames <- vals$traitNames)
    shiny::selectizeInput(inputId  = 'traits',
                          label    = 'Add heatmap(s) (max. 4)',
                          choices  = sort(traitNames),
                          selected = NULL,
                          options = list(maxItems = 4),
                          multiple = T)
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # ui sidebar input for target species
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$ui_reactive <- shiny::renderUI({
    req(vals_targetSpecies <- vals$targetSpecies)
    req(treeChoices <- vals$treeChoices)
    print('render ui reactive')
    div(
      shiny::selectInput(inputId  = 'target',
                         label    = 'Target species',
                         choices  = treeChoices,
                         selected = vals_targetSpecies)
    )
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # ui output for the phylogeny with reactive height
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$ggtree_plot <- shiny::renderUI({
    req(plotHeight <- vals$plotHeight)
    if (!is.null(plotHeight)) {
      print('render plot - height reactive')
      spacing <- input$tree_spacing
      if (is.null(spacing) || is.na(spacing)) spacing <- 1
      spacing <- max(0.5, spacing)
      plot_height <- round(plotHeight * spacing)
      div(style = paste0('width:100%;height:', plot_height, 'px;'),
          ggiraph::girafeOutput('ggtree_panel_1',
                                height = paste0(plot_height, 'px'),
                                width = '100%'))
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 5. Reactive functions ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Read in the tree using ape ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  myTree <- shiny::reactive({
    print('mytree')

    # read in tree
    req(species <- as.numeric(input$species))
    if (!demo) {
      if (length(grep(species_names[species],file_tree))>0) {
        mytree  <- ape::read.tree(file_tree[grep(species_names[species],file_tree)])
      } else {
        stop('Error: No tree found.')
      }
    } else {
      mytree <- demo_tree
    }
    # remove _ from labels
    mytree$tip.label <- gsub("^_","",mytree$tip.label)
    mytree$tip.label <- gsub("_"," ",mytree$tip.label)
    mytree
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Map reactive data ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  geoData <- shiny::reactive({
    print('map reactive data')

    req(species     <- as.numeric(input$species))
    # print(species)

    if (!demo) {
      geo_file <- file_occurrences[grep(species_names[species],file_occurrences)]
    } else {
      geo_file <- ""
    }

    if (length(geo_file)>0) {

      if (!demo) {
        geo_data <- data.table::fread(geo_file)
      } else {
        geo_data <- demo_geo_data
      }

      geo_data <- geo_data |>
        dplyr::mutate(country = dplyr::case_when(
          country == 'Swaziland' ~ 'Eswatini',
          country == 'Burma' ~ 'Myanmar',
          TRUE ~ country))

      geo_data <- dplyr::left_join(geo_data, country_continent_df,
                                   by=c('country'='country.name.en'))

      geo_data$map_filter_col <- paste0(geo_data$country,
                                        '/',
                                        geo_data$species)

    } else {
      geo_data <- NULL
    }
    geo_data
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Start ggtree as reactive ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ggTree <- shiny::reactive({

    print('ggtree')

    req(vals_mytree <- vals$mytree)
    req(target      <- vals$targetSpecies)
    (ladderize   <- input$ladderize)
    (brLength    <- input$brLength)
    (brValue     <- input$branchValue)
    (collapsed_nodes <- vals$collapsed_nodes)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # make a ggtree basde on ladderise, right, brLength inputs
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if (!ladderize) {
      right <- T # not used when ladderize=F
    } else {
      right <- input$right
    }
    if (brLength) {
      branchLen = 'none'
    } else {
      branchLen = 'branch.length'
    }

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # check branch support values
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if (brValue) {
      if ("node.label" %in% names(vals_mytree)) {

        check_value <- sum(grepl('[0-9]',vals_mytree$node.label))
        check_multi <- sum(grepl(  '[/]',vals_mytree$node.label))

        if (check_value > 0) {
          if (check_multi > 0) {
            # if multiple - save original labels
            vals_mytree$node.label.orig <- vals_mytree$node.label
            for (row in 1:length(vals_mytree$node.label)) {
              vals_mytree$node.label[row] <- strsplit(vals_mytree$node.label.orig[row],
                                                      '/')[[1]][1]
            } # for row
          } # if check_multi
          # convert to numeric
          vals_mytree$node.label <- as.numeric(vals_mytree$node.label)
        } # if check_value
      } # node.label
    } # brValue

    # create ggtree with appropriate params
    tree_plot <- ggtree::ggtree(vals_mytree,
                                branch.length = branchLen,
                                ladderize = ladderize,
                                right=right)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # # remove '_' from labels
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # tree_plot$data$label <- gsub("^_","",tree_plot$data$label)
    # tree_plot$data$label <- gsub("_"," ",tree_plot$data$label)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # add offspring and collapsed node information using
    # add_labels_for_collapsed_nodes() function
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    tree_plot$data <- add_labels_for_collapsed_nodes(tree_plot)
    ## pad text ?
    # tree_plot$data[tree_plot$data$isTip,]$os_count <- tree_plot$data[tree_plot$data$isTip,]$label
    # tree_plot$data$os_count <- label_pad(tree_plot$data$os_count)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # which node to expand or collapse
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    is_offspring <- data.table::data.table()
    if (!is.null(collapsed_nodes)) {
      nodes    <- collapsed_nodes
      expand   <- nodes[duplicated(nodes)]  # when a collapsed node is re-selected, expand
      collapse <- nodes[!nodes %in% expand] #

      # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      # if nodes to collapse exist:
      # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      if (length(collapse)>0) {

        # make list of offspring for each node
        if (length(collapse)==1) {
          offspring <- list(tidytree::offspring(tree_plot, collapse))
          names(offspring) <- collapse
        } else {
          offspring <- tidytree::offspring(tree_plot, collapse)
        }

        # loop over nodes to collapse, collapse and check if
        # offspring is target
        for (node in collapse) {
          # check if node is in offspring in other nodes
          idx <- grep(node,names(offspring),invert=T)
          if (length(idx)>0) {
            check_offspring <- offspring[idx]
            is_os <- length(
              unlist(lapply(check_offspring,
                            function(x) {
                              grep(node, x$node)
                            })))
          } else {
            is_os <- 0
          }

          # collapse
          tree_plot <- tree_plot |>
            ggtree::collapse(node=node)

          # check to see if target is in offspring
          is_target <- grep(target,
                            gsub("_", " ",
                                 offspring[[grep(node,
                                                 names(offspring))]]$label))
          if (length(is_target)==0) { is_target <- 0 }

          is_offspring <- rbind(is_offspring,
                                data.table::data.table(
                                  'node'   = node,
                                  'is_os'  = is_os,
                                  'target' = is_target
                                ))
        } # for node

      } # if len>0

      # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      # if nodes to expand exist:
      # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      if (length(expand)>0) {
        for (node in expand) {
          tree_plot <- tree_plot |>
            ggtree::expand(node=node)
        }}

      # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      # keep track of nodes still collapsed
      # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      if (length(collapse)>0) {
        vals$collapsed_nodes <- collapse
      } else {
        vals$collapsed_nodes <- NULL
      }

    } # !null c.nodes

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # add tip text and points to tree and target point in fuchsia
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    tree_plot <- tree_plot +
      ggplot2::geom_point(data=tree_plot$data[tree_plot$data$isTip,],
                          mapping = ggplot2::aes(x = x, y = y, #label = label,
                                                 text=sprintf("Species: %s<br>Node: %s<br>Parent: %s",
                                                              label,node,parent)),
                          color='#007377') +
      ggplot2::geom_point(data=tree_plot$data[tree_plot$data$label==target,],
                          mapping = ggplot2::aes(x = x, y = y, #label = label,
                                                 text=sprintf("Species: %s<br>Node: %s<br>Parent: %s",
                                                              label,node,parent)),
                          color=mid_fuchsia,size=2.5)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # add internal nodes
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    tree_plot <- tree_plot +
      ggplot2::geom_point(data=tree_plot$data[!tree_plot$data$isTip,],
                          mapping = ggplot2::aes(x = x, y = y,
                                                 text=sprintf("Node: %s<br>Parent: %s<br>Support Value: %s",
                                                              node,parent,label)),
                          color='#142C3F')

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # add root node shape
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    tree_plot <- tree_plot +
      ggplot2::geom_point(data=tree_plot$data[tree_plot$data$node==vals$numNodes,],
                          mapping = ggplot2::aes(x = x, y = y,name='node',
                                                 text=sprintf("Root Node: %s<br>Parent: %s",
                                                              node,parent)),
                          shape=15,color=cpalette[7], size=2.5)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # IMPORTANT: order
    # add collapsed node offspring counts - important that this happens after
    # the other labels and points - o/w mucks up click functionality
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if (nrow(is_offspring)>0) {
      for (os in 1:nrow(is_offspring)) {
        # change text to pink if target collapsed
        if (!is.na(is_offspring$target[os]) & is_offspring$target[os]>0) {
          text_col <- mid_fuchsia
          shiny::showNotification(ui = paste0('Warning: Target Species in Collapsed Node.'),
                                  duration = 30,
                                  closeButton = T,
                                  type = 'warning')
        } else {
          text_col <- "#1E22AA"
        }
        if (is_offspring$is_os[os]==0) {
          collapsed_label_gap_multiplier <- if (isTRUE(brLength)) 1.5 else 1
          collapsed_max_x <- max(tree_plot$data$x, na.rm = TRUE)
          collapsed_label_gap <- max(
            abs(collapsed_max_x) * 0.02 * collapsed_label_gap_multiplier,
            0.001 * collapsed_label_gap_multiplier
          )
          tree_plot <- tree_plot +
            # geom_point(data=tree_plot$data[tree_plot$data$node==node,],
            #            ggplot2::aes(x=x, y=y),
            #            shape=19,
            #            size=3.2,
            #            color='#007377') +
            ggplot2::geom_text(#data=new_data,
              data=tree_plot$data[tree_plot$data$node==is_offspring$node[os],],
              ggplot2::aes(x = x + collapsed_label_gap, y = y,
                           label = os_count),
              size=3,
              colour = text_col,
              fontface = 'bold',
              hjust=0,
              vjust=0.5)
        } # if check
      } # for os
    } # if >0

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # add branch support values
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if (brValue) {
      if ("node.label" %in% names(vals_mytree)) {
        # tree_plot <- ggtree::ggtree(vals_mytree,
        #                             branch.length = branchLen,
        #                             ladderize = ladderize,
        #                             right=right,
        #                             ggplot2::aes(color=as.numeric(label),
        #                                 size =as.numeric(label)
        #                             )) +
        tree_plot <- tree_plot + ggtree::geom_tree(ggplot2::aes(color=as.numeric(`label`)),
                                                   linewidth=2) +
                                                # linewidth=as.numeric(`label`))) +
          # ggtree::geom_rootedge(rootedge = .01) +
          ggplot2::scale_color_continuous(#low='#e3aeea',high='#6D2077',
                                          #low='#72f7cd',high='#004d35',
                                          low='grey85',high='grey30',
                                          na.value='transparent',
                                          name='Branch support',
                                          guide=ggplot2::guide_colorbar(
                                            direction='vertical',
                                            barwidth=grid::unit(0.45, 'cm'),
                                            barheight=grid::unit(2.5, 'cm')
                                          )) +
          # ggplot2::scale_size_continuous(range = c(0, 1)) +
          ggplot2::theme(legend.position="none",
                         legend.title=ggplot2::element_text(size=10),
                         legend.text=ggplot2::element_text(size=9))

        # Interactive node hit targets are added after the support-colored
        # branches in the rendering reactive below.
      } else{
        shiny::showNotification(ui = "No Branch Support Value Available.",
                                duration = 30,
                                closeButton = T,
                                type = 'default')
      }
    } # brValue

    tree_plot

  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Get traits for heatmap ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  traitData <- shiny::reactive({

    print('trait data')

    req(nnodes       <- vals$numNodes)
    req(tree_choices <- vals$treeChoices)
    req(species      <- as.numeric(input$species))
    req(target       <- (vals$targetSpecies))
    req(mytree       <- vals$mytree)

    # get degrees of separation - calc using degreesofsep() in functions.R
    pdegsep <- degreesofsep(mytree)
    names(pdegsep)   <- gsub(" ","_",names(pdegsep))
    pdegsep$`Species_` <- gsub(" ","_",pdegsep$`Species_`)
    Tdeg <- data.table::melt(pdegsep[`Species_`==gsub(" ","_",target),],
                             id.vars       = 'Species_',
                             variable.name = 'Species',
                             value.name    = 'Degree of Sep.') # by row
    Tdeg <- Tdeg[,2:3]
    names(Tdeg)[1] <- 'Species_'

    traits_new <- cbind(gsub("_"," ",Tdeg$`Species_`),Tdeg)
    names(traits_new)[1] <- 'Species'

    # read in traits
    if (!demo) {
      if (length(grep(species_names[species],file_traits))>0) {
        # traits <- data.table::fread(file_traits[species])
        traits <- data.table::fread(file_traits[grep(species_names[species],
                                                     file_traits)])
        # rm any duplicates
        traits <- traits[!duplicated(traits),]
        tcols  <- names(traits)[3:ncol(traits)]
        traits[ , (tcols) := lapply(.SD, tools::toTitleCase), .SDcols = tcols]
        # add column data
        traits_sub <- names(traits)[names(traits)!='Species']
        traits_new <- dplyr::left_join(traits_new,traits[,..traits_sub],
                                       by='Species_')
      }
    } else {
      traits <- demo_traits
      # rm any duplicates
      traits <- traits[!duplicated(traits),]
      tcols  <- names(traits)[3:ncol(traits)]
      traits[ , (tcols) := lapply(.SD, tools::toTitleCase), .SDcols = tcols]
      # add column data
      traits_sub <- names(traits)[names(traits)!='Species']
      traits_new <- dplyr::left_join(traits_new,traits[,..traits_sub],
                                     by='Species_')
    }

    # calculate patristic distance
    mytree$tip.label <- gsub(" ","_",mytree$tip.label)
    pdist <- calc_patristic_distance(tree=mytree,type='tips')
    pdist <- data.table::as.data.table(pdist)
    pdist <- cbind(names(pdist),pdist)
    names(pdist)[1] <- 'Species_'

    cols <- c("Species_",gsub(" ","_",target))

    # get patristic distance
    Tdist <- pdist[,..cols]
    Tdist[,2] <- round(Tdist[,2],3)
    names(Tdist)[2] <- 'Patristic Dist.'
    traits_new <- dplyr::left_join(traits_new,Tdist,by='Species_')

    if (!demo) {
      if (length(grep(species_names[species],file_olap))>0) {
        # overlap <- data.table::fread(file_olap[species])
        overlap <- data.table::fread(file_olap[grep(species_names[species],file_olap)])
        names(overlap)[1] <- 'Species'

        # get geographical overlap
        ocols <- c('Species',target)
        Toverlap <- overlap[,..ocols]
        Toverlap[,2] <- Toverlap[,2]*100
        names(Toverlap)[2] <- 'Geo. Overlap'
        traits_new <- dplyr::left_join(traits_new,Toverlap,by='Species')
      }
      #    else {
      #   # calculate geographic overlap if file not present
      #   geo_overlap <- calculate_geographic_overlap(species = species_names[species], target_species = target_species_data)
      #
      #   # assuming the result is a data.table or can be converted to one
      #   geo_overlap <- data.table::as.data.table(geo_overlap)
      #   names(geo_overlap)[1] <- 'Species'
      #
      #   # format the result
      #   ocols <- c('Species', target)
      #   Toverlap <- geo_overlap[, ..ocols]
      #   Toverlap[, 2] <- Toverlap[, 2] * 100
      #   names(Toverlap)[2] <- 'Geo. Overlap'
      #
      #   traits_new <- dplyr::left_join(traits_new, Toverlap, by = 'Species')
      # }
    } #else {
    #   overlap <- demo_overlap
    #   names(overlap)[1] <- 'Species'
    #
    #   # get geographical overlap
    #   ocols <- c('Species',target)
    #   Toverlap <- overlap[,..ocols]
    #   Toverlap[,2] <- Toverlap[,2]*100
    #   names(Toverlap)[2] <- 'Geo. Overlap'
    #   traits_new <- dplyr::left_join(traits_new,Toverlap,by='Species')
    # }


    if (!demo) {
      if (length(grep(species_names[species],file_count))>0) {
        # ccount <- data.table::fread(file_count[species])
        ccount <- data.table::fread(file_count[grep(species_names[species],file_count)])
        ccount <- ccount[,c(1,2)]
        names(ccount) <- c('Species','Cell Count')

        # get cell count
        Tcount <- ccount
        traits_new <- dplyr::left_join(traits_new,Tcount,by='Species')
      }
    } #else {
    #   ccount <- demo_count
    #   ccount <- ccount[,c(1,2)]
    #   names(ccount) <- c('Species','Cell Count')
    #
    #   # get cell count
    #   Tcount <- ccount
    #   traits_new <- dplyr::left_join(traits_new,Tcount,by='Species')
    # }

    col_sub <- names(traits_new)[names(traits_new)!='Species_']
    trait_data <- traits_new[,..col_sub]

    return(trait_data)

  }) # end: traitData

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Click event for node ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  click_data <- shiny::reactive(input$ggtree_panel_1_selected)

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Country lists by Species ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  speciesByCountry <- shiny::reactive({
    print('species')
    req(geo_data <- geoData())
    cnty_list <- list()
    cnty_unq  <- unique(geo_data$country)
    cnty_unq  <- sort(cnty_unq[!is.na(cnty_unq)])
    for (cnty in cnty_unq) {
      sciNames <- sort(unique(geo_data[country == cnty, ]$species))
      cnty_list[[cnty]] <- as.list(paste0(cnty, '/', sciNames))
      names(cnty_list[[cnty]]) <- sciNames
    }
    # print(cnty_list)
    cnty_list
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Country lists by Continent ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  countryByContinent <- shiny::reactive({
    print('country')
    req(geo_data <- geoData())
    con_list <- list()
    con_unq  <- unique(geo_data$continent)
    con_unq  <- sort(con_unq[!is.na(con_unq)])
    for (con in con_unq) {
      ctry <- sort(unique(geo_data[geo_data$continent == con, ]$country))
      con_list[[con]] <- as.list(ctry)
      # con_list[[con]] <- as.list(paste0(con, '/', ctry))
      # names(con_list[[con]]) <- ctry
    }
    con_list
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 6. Observe events ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  observeEvent(input$help,{
    tab <- input$nav

    if (tab=='Phylogeny') {
      bslib::toggle_sidebar(id = 'phylogeny_sidebar',
                            open = TRUE,
                            session = session)
      bslib::accordion_panel_open(id = 'acc',
                                  values = T,
                                  session = session)
      shinyjs::delay(1000,
                     rintrojs::introjs(
                       session,
                       options= list(exitOnOverlayClick = 'false',
                                     overlayOpacity = 0.25,
                                     steps=intro_steps_phylogeny),#[c(-1,-2)]),
                       events = list(onbeforechange = rintrojs::readCallback("switchTabs"))
                     )
      )

    } else if (tab=='Map') {

      bslib::toggle_sidebar(id = 'map_sidebar',
                            open = TRUE,
                            session = session)

      shinyjs::delay(1000,
                     rintrojs::introjs(
                       session,
                       options= list(exitOnOverlayClick = 'false',
                                     overlayOpacity = 0.25,
                                     showBullets = F,
                                     steps=intro_steps_map),
                       events = list(onbeforechange = rintrojs::readCallback("switchTabs"))
                     )
      )

    } else if (tab=='Model') {

      bslib::toggle_sidebar(id = 'model_sidebar',
                            open = TRUE,
                            session = session)

      shinyjs::delay(1000,
                     rintrojs::introjs(
                       session,
                       options= list(exitOnOverlayClick = 'false',
                                     overlayOpacity = 0.25,
                                     showBullets = F,
                                     steps=intro_steps_model),
                       events = list(onbeforechange = rintrojs::readCallback("switchTabs"))
                     )
      )

    } else if (tab=='Report') {

      shinyjs::delay(1000,
                     rintrojs::introjs(
                       session,
                       options= list(exitOnOverlayClick = 'false',
                                     overlayOpacity = 0.25,
                                     showBullets = F,
                                     steps=intro_steps_report),
                       events = list(onbeforechange = rintrojs::readCallback("switchTabs"))
                     )
      )

    } else {

      demo_intro <- ifelse(demo,1,2)
      # demo_intro <- ifelse(demo,-2,-1)
      rintrojs::introjs(
        session,
        options= list(exitOnOverlayClick = 'false',
                      overlayOpacity = 0.25,
                      steps=intro_steps_init[demo_intro]),
        events = list(onbeforechange = rintrojs::readCallback("switchTabs"))
      )

    }

  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Find unique values for ui components ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$species,{
    print('observe species - phylogeny tab')
    mytree <- myTree()

    # find unique species
    tree_choices <- unique(mytree$tip.label)
    tree_choices <- sort(tree_choices[!is.na(tree_choices)])
    # tree_choices <- gsub("^_","",tree_choices)
    # tree_choices <- gsub("_"," ",tree_choices)

    # target species to highlight initially
    species <- as.numeric(input$species)

    # calc height for plot based on number of nodes
    height  <- RoundUp(10*(length(mytree$edge.length)+1),100)

    # work out tip nodes vs internal nodes
    len     <- length(mytree$tip.label)
    # number of tips
    nnodes  <- len+1
    # number of internal nodes
    tnodes  <- length(mytree$edge.length)+1
    # ? important ?
    if (is.odd(len)) {
      len <- len-1
    }

    # set vals$
    vals$treeChoices <- tree_choices
    vals$plotHeight  <- min(max(1000,height),5000)
    vals$numNodes    <- nnodes
    vals$Nodes       <- nnodes
    vals$totNodes    <- tnodes
    vals$lenNodes    <- len

    if (targetSpecies[species]=='') {
      vals$targetSpecies <- tree_choices[1]
    } else {
      vals$targetSpecies <- targetSpecies[species]
    }

    vals$myOG       <- nnodes
    vals$list_nodes <- c(vals$list_nodes,nnodes)
    vals$mytree     <- mytree
    # vals$treeData   <- tree

  }) # end: obs species

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Update the traits for ui ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$species,{
    print('update trait name - phylogeny tab')
    traits <- traitData()
    vals$traitNames <- names(traits)[2:length(names(traits))]
    if (!is.null(vals$traits) || !is.null(input$traits)) {
      shinyjs::enable('update')
    }
    vals$traits     <- NULL
    vals$list_nodes <- vals$numNodes
    vals$collapsed_nodes <- NULL
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Update targetSpecies when target changes ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$target,{
    print('update target - phylogeny tab')
    if (!identical(vals$targetSpecies,input$target)) {
      if (!is.null(vals$traits) || !is.null(input$traits)) {
        shinyjs::enable('update')
      }
      vals$targetSpecies <- input$target
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Select node to collapse/expand ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$collapse,{

    print('collapse event - phylogeny tab')

    req(change_node <- vals$Nodes)
    vals_collapsed_nodes <- vals$collapsed_nodes

    if (!is.null(vals_collapsed_nodes)) {
      collapsed_nodes <- c(vals_collapsed_nodes,change_node)
    } else {
      collapsed_nodes <- change_node
    }
    vals$collapsed_nodes <- collapsed_nodes

    shinyjs::disable('reroot')
    shinyjs::disable('collapse')
    vals$first_click <- TRUE

  }) # end: observe collapse

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Update node input before updating re-root ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(click_data(),{
    print('click event - phylogeny tab')
    selected_id <- click_data()
    req(length(selected_id) > 0)
    req(tree <- ggTree())
    selected_node <- suppressWarnings(as.numeric(selected_id[[length(selected_id)]]))
    req(!is.na(selected_node))
    n_val <- tree$data[tree$data$node == selected_node, , drop = FALSE]
    req(nrow(n_val) == 1)
    new_node <- if (isTRUE(n_val$isTip)) n_val$parent else n_val$node
    req(!is.na(new_node))
    vals$Nodes <- new_node
    vals$first_click <- identical(as.numeric(new_node), as.numeric(vals$myOG))
    shinyjs::enable('reroot')
    shinyjs::enable('collapse')
  }) # end: obs click event

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Re-root to selected node ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(vals$myOG,{
    print('myOG: reroot - phylogeny tab')
    vals_myOG       <- vals$myOG
    vals_mytree     <- vals$mytree
    vals_list_nodes <- vals$list_nodes

    vals$collapsed_nodes <- NULL
    vals$mytree     <- ape::root(vals_mytree, node = vals_myOG)
    vals$list_nodes <- c(vals_list_nodes,vals_myOG)
    vals$Nodes <- vals$numNodes
    vals$myOG  <- vals$numNodes
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Update node for re-root ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$reroot,{
    print('reroot: update myOG - phylogeny tab')
    vals$myOG <- vals$Nodes
    shinyjs::disable('reroot')
    vals$first_click <- TRUE
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Update re-root button based on nodes selected ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(vals$Nodes,{
    print('observe nodes - phylogeny tab')
    if (vals$Nodes!=vals$numNodes) {
      shinyjs::enable('reroot')
      shinyjs::enable('collapse')
    } else {
      shinyjs::disable('reroot')
      shinyjs::disable('collapse')
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Enable/disable reset based on tree config ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(vals$mytree,{
    print('mytree updated - phylogeny tab')
    orig <- myTree()
    if (!identical(vals$mytree,orig)) {
      shinyjs::enable('reset')
    } else {
      shinyjs::disable('reset')
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Enable/disable reset based on collapsed nodes ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(vals$collapsed_nodes,{
    print('Collapsed node update - phylogeny tab')
    cn <- vals$collapsed_nodes
    if (!is.null(cn)) {
      shinyjs::enable('reset')
    } else {
      shinyjs::disable('reset')
    }
  },ignoreNULL = F)


  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Reset to re-root from nodes with first tree ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$reset,{
    print('reset - phylogeny tab')
    vals$mytree <- myTree()
    vals$myOG <- vals$numNodes
    vals$Nodes <- vals$numNodes

    vals$first_click <- TRUE

    # species <- as.numeric(input$species)
    # if (targetSpecies[species]=='') {
    #   vals$targetSpecies <- tree_choices[1]
    # } else {
    #   vals$targetSpecies <- targetSpecies[species]
    # }

    vals$list_nodes <- vals$numNodes
    vals$collapsed_nodes <- NULL

    shinyjs::disable('reroot')
    shinyjs::disable('collapse')
    shinyjs::disable('reset')
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Track pending heatmap settings ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observe({
    traits <- input$traits
    pending <- !identical(vals$traits, traits) ||
      !identical(vals$highlight, isTRUE(input$highlight)) ||
      !identical(vals$show_legend, isTRUE(input$show_legend))
    if (pending) {
      shinyjs::enable('update')
    } else {
      shinyjs::disable('update')
    }
    if (length(traits) == 0L) {
      shinyjs::disable('show_legend')
      shinyjs::disable('highlight')
    } else {
      shinyjs::enable('show_legend')
      shinyjs::enable('highlight')
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Switch for adding heatmap to phylogeny ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$update,{
    print('update heatmap - phylogeny tab')
    vals$heatmap <- length(input$traits) > 0L
    vals$traits <- input$traits
    vals$highlight <- isTRUE(input$highlight)
    vals$show_legend <- isTRUE(input$show_legend)
    shinyjs::disable('update')
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Filters for map ----
  #   - update country and species dropdowns when switching
  #     between study groups
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$nav,{
    # print('observe tabs')
    req(nav <- input$nav)
    if (nav=='Map') {
      print('species - map tab')
      req(treeChoices   <- vals$treeChoices)
      req(vals_targetSpecies <- vals$targetSpecies)
      # req(species_map1  <- vals$species_map1)
      # req(species_map2  <- vals$species_map2)
      (species_val <- vals$study_group)
      req(species  <- names(species_vec[as.numeric(input$species)]))

      if (!identical(species_val,species)) {
        print('study group diff')

        continents <- countryByContinent()
        vals$country <- 'Australia'
        shinyWidgets::updatePickerInput(session  = session,
                                        inputId  = 'country',
                                        selected = 'Australia',
                                        choices  = continents)

        vals$species_map1 <- vals_targetSpecies
        shinyWidgets::updatePickerInput(session  = session,
                                        inputId  = 'species_map1',
                                        selected = vals_targetSpecies,
                                        choices  = treeChoices)

        vals$species_map2 <- treeChoices[1]
        shinyWidgets::updatePickerInput(session  = session,
                                        inputId  = 'species_map2',
                                        selected = treeChoices[1],
                                        choices  = treeChoices)
        # Study Group - keep track of species selection on phylogeny
        vals$study_group <- species
      }

    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # update species list when country is changed
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$country,{

    print('observe country')

    (cntry <- input$country)
    # (cnty_list <- speciesByCountry())
    (target  <- vals$targetSpecies)
    (choices <- vals$treeChoices)
    req(species_map1  <- input$species_map1)
    req(species_map2  <- input$species_map2)

    req(geo_data <- geoData())
    sciNames  <- sort(unique(geo_data[country %in% cntry, ]$species))

    # print(country)
    # new_list <- cnty_list[names(cnty_list) %in% country]

    # make sure species is in tree
    new_list <- sciNames[sciNames %in% choices]

    # if (target %in% new_list) {
    #   mapSpecies <- target
    # } else {
    #   mapSpecies <- new_list[1]
    # }
    if (!target %in% new_list) {
      shiny::showNotification(ui = 'Note: Target species is not in the
                              countries selected.',
                              duration = 25,
                              type = 'message')
    }
    # make sure target is available and if already selected
    # make first species
    if (species_map1 %in% new_list) {
      mapSpecies1 <- species_map1
    } else {
      shiny::showNotification(ui = 'Warning: Species 1 is not in the
                              countries selected. Reverting to first
                              species in list that is present.',
                              duration = 25,
                              type = 'warning')
      mapSpecies1 <- new_list[1]
    }
    if (species_map2 %in% new_list) {
      mapSpecies2 <- species_map2
    } else {
      shiny::showNotification(ui = 'Warning: Species 2 is not in the
                              countries selected. Reverting to first
                              species in list that is present.',
                              duration = 25,
                              type = 'warning')
      mapSpecies2 <- new_list[1]
    }

    shinyWidgets::updatePickerInput(session  = session,
                                    inputId  = 'species_map1',
                                    selected = mapSpecies1,
                                    # selected = paste0(country,"/",vals$targetSpecies),
                                    choices  = new_list)
    shinyWidgets::updatePickerInput(session  = session,
                                    inputId  = 'species_map2',
                                    selected = mapSpecies2,#sciNames[1],
                                    # selected = paste0(country,"/",vals$targetSpecies),
                                    choices  = new_list)

    if (is.null(cntry)) {
      shinyjs::runjs("$('#species_map1').prop('disabled', true);")
      shinyjs::runjs("$('#species_map1').selectpicker('refresh');")
      shinyjs::runjs("$('#species_map2').prop('disabled', true);")
      shinyjs::runjs("$('#species_map2').selectpicker('refresh');")
    } else {
      shinyjs::runjs("$('#species_map1').prop('disabled', false);")
      shinyjs::runjs("$('#species_map1').selectpicker('refresh');")
      shinyjs::runjs("$('#species_map2').prop('disabled', false);")
      shinyjs::runjs("$('#species_map2').selectpicker('refresh');")
    }

    vals$species_map1 <- mapSpecies1
    vals$species_map2 <- mapSpecies2 #sciNames[1]

  },ignoreNULL = F,ignoreInit = F)

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Make sure vals is populated
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$country,{
    req(country_val <- vals$country)
    req(country     <- input$country)
    print('country input')
    if (!identical(country_val,country)) {
      vals$country <- country
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Make sure vals is populated
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$species_map1,{
    req(species_map_val <- vals$species_map1)
    req(species_map     <- input$species_map1)
    print('species1 input')
    if (species_map_val != species_map) {
      vals$species_map1 <- species_map
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # Make sure vals is populated
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observeEvent(input$species_map2,{
    req(species_map_val <- vals$species_map2)
    req(species_map     <- input$species_map2)
    print('species2 input')
    if (species_map_val != species_map) {
      vals$species_map2 <- species_map
    }
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 7. Render output ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Table for ranking species ----
  # https://stackoverflow.com/questions/58805058/issues-while-updating-cell-in-r-shiny-datatable
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # output$test_list <- DT::renderDataTable({
  #   print('test list')
  #
  #   (treeChoices <- vals$treeChoices)
  #   species_list <- data.table::data.table(Species = treeChoices,
  #                              Rank = rep(0,length(treeChoices)))
  #
  #   DT::datatable(species_list,
  #                 extensions = 'Buttons',
  #                 options = list(pageLength=50,
  #                                dom = 'Bfrtip',
  #                                buttons = c('csv')),
  #                 rownames = F,class = 'compact',
  #                 editable = list(target = 'cell',
  #                                 disable = list(columns = c(0)))
  #   ) |>
  #     DT::formatStyle(columns = c(1,2), fontSize = '12px')
  #
  # })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## GGTREE panels with ggiraph interactivity ----
  # Each panel uses the same y scale so every heatmap row stays aligned to its
  # species tip in the tree.
  phylogeny_ggplots <- shiny::reactive({
    req(target <- vals$targetSpecies)
    tree_plot <- ggTree()
    req(!is.null(tree_plot))

    tips <- tree_plot$data[tree_plot$data$isTip, , drop = FALSE]
    req(nrow(tips) > 0)
    # Collapsed clades can sit below the lowest remaining tip. Include every
    # visible node when setting the shared tree and heatmap limits.
    visible_nodes <- is.finite(tree_plot$data$x) & is.finite(tree_plot$data$y)
    req(any(visible_nodes))
    y_limits <- range(tree_plot$data$y[visible_nodes]) + c(-0.5, 0.5)
    max_x <- max(tree_plot$data$x, na.rm = TRUE)
    x_span <- diff(range(tree_plot$data$x, na.rm = TRUE))
    if (!is.finite(x_span) || x_span <= 0) x_span <- max(abs(max_x), 1)
    max_chars <- max(nchar(as.character(tips$label)), na.rm = TRUE)
    cladogram_gap_multiplier <- if (isTRUE(input$brLength)) 1.5 else 1
    label_gap <- max(abs(max_x) * 0.02 * cladogram_gap_multiplier,
                     0.001 * cladogram_gap_multiplier)
    n_heatmaps <- if (isTRUE(vals$heatmap)) length(vals$traits) else 0L
    n_heatmaps <- min(n_heatmaps, 4L)
    heatmap_fraction <- 0.14
    main_fraction <- 1 - n_heatmaps * heatmap_fraction
    container_width <- session$clientData$output_ggtree_plot_width
    if (length(container_width) != 1L || !is.finite(container_width) || container_width <= 0) {
      container_width <- 1200
    }
    tree_panel_width <- max(1, container_width * main_fraction)
    label_font_size <- 3.2
    label_char_width_px <- label_font_size * 96 / 25.4 * 0.55
    # Leave extra room for long cladogram labels and collected legends.
    label_width <- cladogram_gap_multiplier * max_chars * label_char_width_px * x_span /
      tree_panel_width
    x_limits <- c(min(tree_plot$data$x, na.rm = TRUE) - label_gap,
                  max_x + label_gap + label_width + x_span * 0.01)

    non_target_tips <- tips[!is.na(tips$label) & tips$label != target, , drop = FALSE]
    target_tip <- tips[!is.na(tips$label) & tips$label == target, , drop = FALSE]
    tree_plot <- tree_plot +
      ggplot2::geom_text(
        data = non_target_tips,
        mapping = ggplot2::aes(x = x + label_gap, y = y, label = label),
        size = label_font_size, hjust = 0, vjust = 0.5
      ) +
      ggplot2::geom_text(
        data = target_tip,
        mapping = ggplot2::aes(x = x + label_gap, y = y, label = label),
        size = label_font_size, hjust = 0, vjust = 0.5,
        colour = mid_fuchsia, fontface = 'bold'
      )

    node_data <- tree_plot$data[!is.na(tree_plot$data$parent), , drop = FALSE]
    node_data$node_tooltip <- ifelse(
      node_data$isTip,
      paste0('Species: ', node_data$label, '<br>Node: ', node_data$node,
             '<br>Parent: ', node_data$parent),
      paste0('Node: ', node_data$node, '<br>Parent: ', node_data$parent,
             '<br>Support Value: ', node_data$label)
    )
    tree_plot <- tree_plot +
      ggiraph::geom_point_interactive(
        data = node_data,
        mapping = ggplot2::aes(x = x, y = y, data_id = as.character(node),
                               tooltip = node_tooltip),
        shape = 21, colour = '#007377', fill = 'white',
        size = 2.5, stroke = 1, alpha = 0.01
      ) +
      ggplot2::coord_cartesian(xlim = x_limits, ylim = y_limits,
                               expand = FALSE, clip = 'off') +
      ggplot2::scale_y_continuous(expand = c(0, 0)) +
      ggplot2::theme(plot.margin = ggplot2::margin(23, 4, 12, 4),
                     axis.title = ggplot2::element_blank(),
                     axis.text = ggplot2::element_blank(),
                     axis.ticks = ggplot2::element_blank())

    selected <- tree_plot$data[tree_plot$data$node == vals$Nodes, , drop = FALSE]
    if (nrow(selected) == 1 && !isTRUE(vals$first_click)) {
      tree_plot <- tree_plot + ggplot2::geom_point(
        data = selected, mapping = ggplot2::aes(x = x, y = y),
        shape = 23, size = 3.5, fill = cblues[2], colour = cblues[2]
      )
    }

    heatmap_plots <- tryCatch({
      plots <- list()
      trait_vals <- vals$traits
      trait_data <- traitData()
      show_legend <- isTRUE(vals$show_legend)
      highlight <- isTRUE(vals$highlight)
      collapsed_nodes <- vals$collapsed_nodes

      if (isTRUE(vals$heatmap) && length(trait_vals) > 0) {
        joined_tips <- dplyr::left_join(
          tips, trait_data, by = c('label' = 'Species')
        )
        trait_order <- sort(unlist(lapply(
          joined_tips[, trait_vals, drop = FALSE], typeof
        )))
        trait_names <- names(trait_order)

        for (i in seq_along(trait_names)) {
          trait <- trait_names[i]
          joined_tree <- dplyr::left_join(
            tree_plot$data, trait_data, by = c('label' = 'Species')
          )
          hm_data <- joined_tree[joined_tree$isTip, , drop = FALSE]
          if (!is.null(collapsed_nodes)) {
            collapsed_data <- joined_tree[
              joined_tree$node %in% unique(collapsed_nodes), , drop = FALSE
            ]
            if (nrow(collapsed_data) > 0) {
              collapsed_data$label <- collapsed_data$os_count
              collapsed_data[[trait]] <- NA
              hm_data <- dplyr::bind_rows(hm_data, collapsed_data)
            }
          }
          target_traits <- hm_data[hm_data$label == target, , drop = FALSE]
          discrete <- is.character(hm_data[[trait]])

          if (discrete) {
            category_counts <- sort(table(hm_data[[trait]]), decreasing = TRUE)
            if (length(category_counts) > 5) {
              too_many <- names(category_counts)[5:length(category_counts)]
              hm_data[[trait]][hm_data[[trait]] %in% too_many] <- paste0('Others (', trait, ')')
              shiny::showNotification(
                paste0('Warning: Number of category for ', trait,
                       ' exceeds 5. Categories beyond the first four are grouped.'),
                duration = 30, closeButton = TRUE, type = 'warning'
              )
            }
            category <- sort(unique(hm_data[[trait]]))
            if (highlight) {
              vals_for_fill <- rep('#D9D9D9', length(category))
              target_value <- target_traits[[trait]][[1]]
              if (!is.na(target_value) && target_value %in% names(category_counts) &&
                  length(category_counts) > 5 && target_value %in% too_many) {
                target_value <- paste0('Others (', trait, ')')
              }
              vals_for_fill[match(target_value, category)] <- highlight_col
            } else if (show_legend) {
              palette_start <- 1 + (i - 1) * 5
              vals_for_fill <- rep(
                pal_5sec[palette_start:min(palette_start + 4, length(pal_5sec))],
                length.out = length(category)
              )
            } else {
              vals_for_fill <- rep(pal_5sec, length.out = length(category))
            }
            fill_scale <- ggplot2::scale_fill_manual(
              values = stats::setNames(vals_for_fill, category),
              breaks = category, na.value = 'white', name = trait
            )
          } else {
            pal_index <- if (show_legend) i else 1
            pal_index <- min(pal_index, length(heatmap_pals))
            spal <- if (heatmap_pals[pal_index] == 'bilbao') -1 else 1
            fill_scale <- scico::scale_fill_scico(
              palette = heatmap_pals[pal_index], begin = begin_pal, end = end_pal,
              na.value = 'white', direction = unname(dir_pal[trait]) * spal,
              name = trait
            )
          }
          legend_guide <- if (discrete) {
            ggplot2::guide_legend(ncol = 1, byrow = TRUE, title.position = 'top')
          } else {
            ggplot2::guide_colorbar(
              direction = 'vertical',
              title.position = 'top',
              barwidth = grid::unit(0.45, 'cm'),
              barheight = grid::unit(2.5, 'cm')
            )
          }

          hm_data$tooltip_text <- paste0(
            trait, ': ', hm_data[[trait]], '<br>Species: ', hm_data$label
          )
          hm_plot <- ggplot2::ggplot(
            hm_data,
            ggplot2::aes(x = 1, y = y, fill = .data[[trait]],
                         tooltip = tooltip_text, data_id = as.character(node))
          ) +
            ggiraph::geom_tile_interactive(width = 0.9, height = 1) +
            fill_scale +
            ggplot2::guides(
              fill = if (show_legend) legend_guide else 'none'
            ) +
            ggplot2::scale_x_continuous(
              breaks = 1, labels = trait, limits = c(0.5, 1.5),
              position = 'top', expand = c(0, 0)
            ) +
            ggplot2::scale_y_continuous(limits = y_limits, expand = c(0, 0)) +
            ggplot2::coord_cartesian(ylim = y_limits, expand = FALSE) +
            ggplot2::theme_minimal() +
            ggplot2::theme(
              axis.title = ggplot2::element_blank(),
              axis.text.x = ggplot2::element_text(
                size = 11, angle = 0, vjust = 0,
                margin = ggplot2::margin(b = 0)
              ),
              axis.text.y = ggplot2::element_blank(),
              axis.ticks = ggplot2::element_blank(),
              panel.grid = ggplot2::element_blank(),
              plot.margin = ggplot2::margin(12, 2, 12, 2),
              legend.position = if (show_legend) 'right' else 'none',
              legend.direction = 'vertical',
              legend.title = ggplot2::element_text(size = 10, hjust = 0),
              legend.text = ggplot2::element_text(size = 9),
              legend.key.width = grid::unit(0.35, 'cm'),
              legend.key.height = grid::unit(0.22, 'cm'),
              legend.spacing.x = grid::unit(0.05, 'cm'),
              legend.margin = ggplot2::margin(0),
              legend.box.margin = ggplot2::margin(0)
            )
          if (nrow(target_traits) == 1) {
            hm_plot <- hm_plot + ggplot2::annotate(
              'rect', xmin = 0.5, xmax = 1.5,
              ymin = target_traits$y - 0.5, ymax = target_traits$y + 0.5,
              colour = mid_fuchsia, fill = NA, linewidth = 0.5
            )
          }
          plots[[length(plots) + 1L]] <- hm_plot
        }
      }
      plots
    }, error = function(error) {
      shiny::showNotification(
        paste('Heatmap could not be drawn:', conditionMessage(error)),
        duration = 30, closeButton = TRUE, type = 'error'
      )
      list()
    })
    c(list(tree_plot), heatmap_plots)
  })

  phylogeny_plots <- shiny::reactive({
    plots <- phylogeny_ggplots()
    spacing <- input$tree_spacing
    if (is.null(spacing) || is.na(spacing)) spacing <- 1
    spacing <- max(0.5, spacing)
    n_heatmaps <- max(0L, length(plots) - 1L)
    heatmap_fraction <- 0.14
    panel_fractions <- c(1 - n_heatmaps * heatmap_fraction,
                         rep(heatmap_fraction, n_heatmaps))
    container_width <- session$clientData$output_ggtree_plot_width
    if (length(container_width) != 1L || !is.finite(container_width) || container_width <= 0) {
      container_width <- 1200
    }
    plot_height <- round(vals$plotHeight * spacing)
    combined_plot <- patchwork::wrap_plots(
      plots, nrow = 1, widths = panel_fractions
    ) + patchwork::plot_layout(guides = 'collect')
    combined_plot <- combined_plot & ggplot2::theme(
      legend.position = 'right',
      legend.justification = c(1, 1),
      legend.box = 'vertical',
      legend.box.just = 'left',
      legend.text = ggplot2::element_text(size = 9)
    )
    ggiraph::girafe(
      ggobj = combined_plot,
      width_svg = max(1, container_width / 96),
      height_svg = max(1, plot_height / 96),
      options = list(
        ggiraph::opts_tooltip(opacity = 0.95),
        ggiraph::opts_hover(css = 'stroke-width:2px;'),
        ggiraph::opts_zoom(max = 5, default_on = FALSE),
        ggiraph::opts_toolbar(
          saveaspng = FALSE, hidden = c('saveaspng', 'zoom_rect')
        ),
        ggiraph::opts_selection(type = 'single', only_shiny = TRUE,
                                css = 'stroke:#142C3F;stroke-width:2px;')
      )
    )
  })

  output$ggtree_panel_1 <- ggiraph::renderGirafe({
    input$tree_spacing
    phylogeny_plots()
  })

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Map ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  #https://stackoverflow.com/questions/49538465/changing-leaflet-markercluster-icon-color-inheriting-the-rest-of-the-default-cs
  #https://stackoverflow.com/questions/33600021/leaflet-for-r-how-to-customize-the-coloring-of-clusters
  #https://github.com/Leaflet/Leaflet.markercluster
  output$map <- leaflet::renderLeaflet({
    print('map')

    (cntry        <- vals$country)
    (species_map1 <- vals$species_map1)
    (species_map2 <- vals$species_map2)

    min_zoom  <-   2
    max_zoom  <-  18

    req(geo_data <- geoData())
    # if (!is.null(cntry)) {
    geo_data <- geo_data[country %in% cntry,]
    # }
    # print(geo_data)

    if (!is.null(geo_data) & nrow(geo_data)!=0) {

      # if (!is.null(species_map)) {
      #   print(species_map)
      #   # print(strsplit(species_map,'/'))
      #   # spec <- strsplit(species_map,'/')[[1]][2]
      #   # cnty <- strsplit(species_map,'/')[[1]][1]
      #   # geo_data <- geo_data[species %in% spec &
      #   #                             country %in% cnty,]
      #   geo_data <- geo_data[map_filter_col %in% species_map,]
      # }

      if (!is.null(species_map1)) {
        # print(species_map1)
        geo_data1 <- geo_data[species %in% species_map1,]
        # geo_data1 <- geo_data[map_filter_col %in% species_map1,]
        geo_data1$years <- substr(geo_data1$eventDate,1,4)
      }

      if (!is.null(species_map2)) {
        # print(species_map2)
        geo_data2 <- geo_data[species %in% species_map2,]
        # geo_data2 <- geo_data[map_filter_col %in% species_map2,]
        geo_data2$years <- substr(geo_data2$eventDate,1,4)
      }

      # format the year
      # years <- sapply(geo_data$eventDate, function(x) {
      #   if (is.na(x)) {
      #     ""
      #   } else {
      #     substr(x, 1, 4)  # Extract the first 4 characters (the year)
      #   }
      # })
      #
      # geo_data$years <- substr(geo_data$eventDate,1,4)
      # # print(years)

      # # Create a color palette based on unique values in the "species" column
      # unique_scientific_names <- unique(geo_data$species)
      # color_palette <- colorFactor("Set1", domain = unique_scientific_names)

      # calculate the values from geo_data
      buffer_degrees <- 1.0
      if (!is.null(species_map1) & is.null(species_map2)) {
        minLat <- min(geo_data1$decimalLatitude) - buffer_degrees
        maxLat <- max(geo_data1$decimalLatitude) + buffer_degrees
        minLon <- min(geo_data1$decimalLongitude) - buffer_degrees
        maxLon <- max(geo_data1$decimalLongitude) + buffer_degrees
        vLat   <- mean(geo_data1$decimalLatitude)
        vLon   <- mean(geo_data1$decimalLongitude)
      } else if (!is.null(species_map2) & is.null(species_map1)) {
        minLat <- min(geo_data2$decimalLatitude) - buffer_degrees
        maxLat <- max(geo_data2$decimalLatitude) + buffer_degrees
        minLon <- min(geo_data2$decimalLongitude) - buffer_degrees
        maxLon <- max(geo_data2$decimalLongitude) + buffer_degrees
        vLat   <- mean(geo_data2$decimalLatitude)
        vLon   <- mean(geo_data2$decimalLongitude)
      } else if (!is.null(species_map1) & !is.null(species_map2)) {
        minLat <- min(geo_data1$decimalLatitude,
                      geo_data2$decimalLatitude) - buffer_degrees
        maxLat <- max(geo_data1$decimalLatitude,
                      geo_data2$decimalLatitude) + buffer_degrees
        minLon <- min(geo_data1$decimalLongitude,
                      geo_data1$decimalLongitude) - buffer_degrees
        maxLon <- max(geo_data1$decimalLongitude,
                      geo_data2$decimalLongitude) + buffer_degrees
        vLat   <- mean(geo_data1$decimalLatitude)
        vLon   <- mean(geo_data1$decimalLongitude)
      } else {
        minLat <- -90
        maxLat <- 90
        minLon <- -180
        maxLon <- 180
        vLat   <- 0
        vLon   <- 0
      }

      map <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = min_zoom,
                                                                maxZoom = max_zoom#,
                                                                # attributionControl = FALSE
      )) |>
      #  leaflet::addProviderTiles(provider = leaflet::providers$CartoDB.Positron,
      #                           # group = "Carto",
      #                           options = leaflet::providerTileOptions(zIndex=-10))
      
      leaflet::addProviderTiles(
        leaflet::providers$Esri.WorldGrayCanvas,
        options = leaflet::providerTileOptions(zIndex = -10)
      )

      if (!is.null(species_map1)) {
        map <- map |> leaflet.extras::addHeatmap(data = geo_data1,
                                                 lng = ~decimalLongitude,
                                                 lat = ~decimalLatitude,
                                                 group = ~species,
                                                 gradient = '#007377',
                                                 radius = 8,   # circle size
                                                 minOpacity = .4,
                                                 max = 50,
                                                 cellSize = 1, # no merging
                                                 blur = 1)
      }

      if (!is.null(species_map2)) {
        map <- map |> leaflet.extras::addHeatmap(data = geo_data2,
                                                 lng = ~decimalLongitude,
                                                 lat = ~decimalLatitude,
                                                 gradient = '#6D2077',
                                                 radius = 8,
                                                 minOpacity = .4,
                                                 group = ~species,
                                                 cellSize = 1,
                                                 max = 50,
                                                 blur = 1)
      }

      # add legend
      if (!is.null(species_map1) & is.null(species_map2)) {
        map <- map |>
          leaflet::addLegend(position = 'bottomright',
                             colors   = c('#007377'),
                             labels   = c(species_map1))
      } else if (!is.null(species_map2) & is.null(species_map1)) {
        map <- map |>
          leaflet::addLegend(position = 'bottomright',
                             colors   = c('#6D2077'),
                             labels   = c(species_map2))
      } else if (!is.null(species_map1) & !is.null(species_map2)) {
        map <- map |>
          # https://roh.engineering/posts/2021/05/map-symbols-and-size-legends-for-leaflet/
          # leaflet::addLegend(position = 'bottomright',
          #                    pal      = color_palette,
          #                    values   = geo_data$species)
          leaflet::addLegend(position = 'bottomright',
                             colors   = c('#007377','#6D2077'),
                             labels   = c(species_map1,species_map2))
      }

      map <- map |>
        # leaflet::addCircleMarkers(data  = geo_data,
        #                  lng   = ~decimalLongitude,
        #                  lat   = ~decimalLatitude,
        #                  popup = ~paste0(species, "<br>",
        #                                       years, "<br>",
        #                                       country),
        #                  fillOpacity = 0.7,
        #                  stroke      = FALSE,  # Set marker outlines to transparent
        #                  fillColor = ~color_palette(species),
        #                  clusterOptions = markerClusterOptions(spiderfyOnMaxZoom = T,
        #                                                        # freezeAtZoom = 10,
      #                                                        removeOutsideVisibleBounds = T,
      #                                                        disableClusteringAtZoom = 8,
      #                                                        zoomToBoundsOnClick = T)
      #                  ) |>
      leaflet::setView(lng = vLon, lat = vLat, zoom = min_zoom) |>
        leaflet::fitBounds(lng1 = minLon, lat1 = minLat, lng2 = maxLon, lat2 = maxLat) |>
        # leaflet::setMaxBounds(lng1 = minLon, lat1 = minLat, lng2 = maxLon, lat2 = maxLat) |>
        # leaflet::setMaxBounds(lat1 = -90,lat2 = 90,lng1 = -180,lng2 = 180) |>
        leaflet::addScaleBar(position = "bottomleft") |>

        # Add a function to zoom back out
        leaflet::addEasyButton(leaflet::easyButton(
          icon="fa-globe", title="Zoom to Level 2",
          onClick=leaflet::JS("function(btn, map){ map.setZoom(2); }"))) |>

        # Add a locate button
        leaflet::addEasyButton(leaflet::easyButton(
          icon="fa-crosshairs", title="Locate Me",
          onClick=leaflet::JS("function(btn, map){ map.locate({setView: true}); }"))) |>

        ## Add Print functionality for Leaflet

        # https://github.com/rowanwins/leaflet-easyPrint
        # https://github.com/trafficonese/leaflet.extras2/blob/master/inst/examples/easyprint_app.R
        leaflet.extras2::addEasyprint(
          options = leaflet.extras2::easyprintOptions(
            title = "Save map",
            position = "topleft",
            sizeModes = list("CurrentSize"),
            defaultSizeTitles = list(
              "CurrentSize" = "The current map extent"#,
              # "A4Landscape" = "A4 (Landscape) extent",
              # "A4Portrait" = "A4  (Portrait) extent"
            ),
            exportOnly = TRUE,
            hideControlContainer = FALSE,
            # hide the buttons when printing
            hideClasses = c('leaflet-control-zoom',
                            'leaflet-control-easyPrint',
                            'easy-button-button'),
            filename = paste0("Species_occurrence_map_",
                              gsub(" ","_",species_map1),
                              "_and_",
                              gsub(" ","_",species_map2))))
    } else {
      print('no data')
      map <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = min_zoom,
                                                                maxZoom = max_zoom)) |>
        # leaflet::addTiles()
        leaflet::addProviderTiles(provider = leaflet::providers$CartoDB.Positron,
                                  # group = "Carto",
                                  options = leaflet::providerTileOptions(zIndex=-10))
    }

  }) # renderLeaflet

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Model ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$model <- leaflet::renderLeaflet({
    print('model')
    # print(paste0('model_method: ', input$model_method))
    # print(paste0('model_timespan: ', input$model_timespan))
    # print(paste0('model_species: ', input$model_species))
    # print(paste0('study_group: ', names(species_vec)[as.numeric(input$species)]))

    req(model_species <- input$model_species)
    model_method  <- input$model_method
    species       <- input$species
    target        <- vals$targetSpecies

    if (!demo) {
      model_path <- paste0(data_path,
                           names(species_vec)[as.numeric(species)],
                           "/sdm/" ,
                           model_method,
                           "_results/chelsa2.1_bio/",
                           gsub(" ", "_", model_species), "/")
    }

     if (model_method == "maxent") {

       if (!demo) {
        model_file      <- paste0(model_path, "maxent_predict.grd")
        thresholds_file <- paste0(model_path, "maxent_thresholds.csv")

        # Check if model file and thresholds file exist
        if (!file.exists(model_file) || !file.exists(thresholds_file)) {
          shiny::showNotification("No MaxEnt results found for this species",
                                  type = "warning")
          return(NULL)
        }

        # print(paste0('model_file: ', model_file))
        # print(paste0('thresholds_file: ', thresholds_file))
        thresholds <- utils::read.csv(thresholds_file, header = TRUE)

        model_result_grd <- terra::rast(model_file)
        model_result_grd <- terra::project(model_result_grd, "EPSG:4326")

        # Crop raster
        disp_win_wgs84 <- sf::st_sfc(sf::st_point(c(-180, -89)),
                                     sf::st_point(c(180, 89)),
                                     crs = 4326)
        bb <- sf::st_bbox(disp_win_wgs84) #Get the bounding box
        #crop the rasters to the extent
        cropped_model_result_grd <- terra::crop(model_result_grd, terra::ext(bb))

       } else {

         # Check if model file and thresholds file exist
         if (model_species!=target) {
           shiny::showNotification("No MaxEnt results found for this species",
                                   type = "warning")
           return(NULL)
         }

         thresholds       <- demo_thresholds
         # Convert to spatRaster
         # model_result_grd <- methods::as(demo_maxent,'SpatRaster')

         cropped_model_result_grd <- demo_maxent

       }

        selected_columns <- thresholds |>
          dplyr::select('kappa', 'spec_sens', 'equal_sens_spec',
                        'sensitivity_0.9') |>
          tidyr::pivot_longer(cols = tidyr::everything(),
                              names_to = "threshold",
                              values_to = "value") |>
          dplyr::arrange(value)

        # Extract values and labels from the data
        values <- selected_columns$value
        labels <- selected_columns$threshold

        min_zoom  <-  2
        max_zoom  <-  18

        maxent_colors <- leaflet::colorBin(palette = c("transparent",
                                                       "#FFFF00", "#FFA500",
                                                       "#FF0000", "#FF0000"),
                                           domain = c(0, values, 1),
                                           na.color = "transparent",
                                           alpha = TRUE,
                                           reverse = FALSE,
                                           bins = 5)
        # Plot MaxEnt results
        leaflet::leaflet(options = leaflet::leafletOptions(minZoom = min_zoom,
                                                           maxZoom = max_zoom)) |>
          leaflet::setView(lng = 133, lat = -25, zoom = 4) |>
          leaflet::addTiles() |>
          leaflet::addRasterImage(cropped_model_result_grd,
                                  colors = maxent_colors,
                                  opacity = 0.8,
                                  project = TRUE) |>
          leaflet::addLegend(pal = maxent_colors,
                             values = terra::values(cropped_model_result_grd),
                             title = "Presence probability",
                             position = "bottomleft") |>

          # Add a function to zoom back out
          leaflet::addEasyButton(leaflet::easyButton(
            icon="fa-globe", title="Zoom to Level 2",
            onClick=leaflet::JS("function(btn, map){ map.setZoom(2); }"))) |>

          # Add a locate button
          leaflet::addEasyButton(leaflet::easyButton(
            icon="fa-crosshairs", title="Locate Me",
            onClick=leaflet::JS("function(btn, map){ map.locate({setView: true}); }"))) |>

          ## Add Print functionality for Leaflet
          leaflet.extras2::addEasyprint(
            options = leaflet.extras2::easyprintOptions(
              title = "Save map",
              position = "topleft",
              sizeModes = list("CurrentSize"#,
              ),
              defaultSizeTitles = list(
                "CurrentSize" = "The current map extent"#,
              ),
              exportOnly = TRUE,
              hideControlContainer = FALSE,
              # hide the buttons when printing
              hideClasses = c('leaflet-control-zoom',
                              'leaflet-control-easyPrint',
                              'easy-button-button'),
              filename = paste0("SDM_MaxEnt_map_",
                                gsub(" ","_",model_species)
              )))

      } else if (model_method == "climatch") {

        if (!demo) {

        model_file <- paste0(model_path, "climatch_predict.grd")

        # Check if model file exists
        if (!file.exists(model_file)) {
          shiny::showNotification("No CLIMATCH results found for this species",
                                  type = "warning")
          return(NULL)
        }

        print(paste0('model_file: ', model_file))

        model_result_grd <- terra::rast(model_file)
        model_result_grd <- terra::project(model_result_grd, "EPSG:4326")

        # Crop raster
        disp_win_wgs84 <- sf::st_sfc(sf::st_point(c(-180, -89)),
                                     sf::st_point(c(180, 89)),
                                     crs = 4326)
        bb <- sf::st_bbox(disp_win_wgs84) #Get the bounding box
        #crop the rasters to the extent
        cropped_model_result_grd <- terra::crop(model_result_grd, terra::ext(bb))

        } else {

          # Check if model file exists
          if (model_species!=target) {
            shiny::showNotification("No CLIMATCH results found for this species",
                                    type = "warning")
            return(NULL)
          }

          # Convert to spatRaster
          # model_result_grd <- methods::as(demo_clim,'SpatRaster')

          cropped_model_result_grd <- demo_clim

        }

        min_zoom  <-  2
        max_zoom  <-  18

        climatch_colors <- leaflet::colorBin(palette = c("darkgreen",
                                                         "chartreuse4",
                                                         "chartreuse2",
                                                         "yellow",
                                                         "gold1",
                                                         "orange",
                                                         "orange3",
                                                         "red",
                                                         "red4",
                                                         "purple4"),
                                             domain = c(0, 1, 2, 3, 4, 5,
                                                        6, 7, 8, 9, 10),
                                             na.color = "transparent",
                                             alpha = TRUE,
                                             reverse = FALSE,
                                             bins = 10)

        # Plot CLIMATCH results
        leaflet::leaflet(options = leaflet::leafletOptions(minZoom = min_zoom,
                                                           maxZoom = max_zoom)) |>
          leaflet::setView(lng = 133, lat = -25, zoom = 4) |>
          leaflet::addTiles() |>
          leaflet::addRasterImage(cropped_model_result_grd,
                                  colors = climatch_colors,
                                  opacity = 0.8,
                                  project = TRUE) |>
          leaflet::addLegend(pal = climatch_colors,
                             values = terra::values(cropped_model_result_grd),
                             title = "CLIMATCH score",
                             position = "bottomleft") |>

          # Add a function to zoom back out
          leaflet::addEasyButton(leaflet::easyButton(
            icon="fa-globe", title="Zoom to Level 2",
            onClick=leaflet::JS("function(btn, map){ map.setZoom(2); }"))) |>

          # Add a locate button
          leaflet::addEasyButton(leaflet::easyButton(
            icon="fa-crosshairs", title="Locate Me",
            onClick=leaflet::JS("function(btn, map){ map.locate({setView: true}); }"))) |>

          leaflet.extras2::addEasyprint(
            options = leaflet.extras2::easyprintOptions(
              title = "Save map",
              position = "topleft",
              sizeModes = list("CurrentSize"),
              defaultSizeTitles = list(
                "CurrentSize" = "The current map extent"),
              exportOnly = TRUE,
              hideControlContainer = FALSE,
              # hide the buttons when printing
              hideClasses = c('leaflet-control-zoom',
                              'leaflet-control-easyPrint',
                              'easy-button-button'),
              filename = paste0("SDM_CLIMATCH_map_",
                                gsub(" ","_",model_species)
              )))

      }

    # } else { # demo
    #
    #   leaflet::leaflet() |>
    #     leaflet::addTiles()
    #
    # }

  }) # renderLeaflet

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Report table ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  output$report_table <- DT::renderDataTable({
    print('report table')

    # Get data from the reactive function
    trait_data <- traitData()

    # Ensure the columns exist in the trait_data
    if (!all(c("Degree of Sep.", "Patristic Dist.") %in% names(trait_data))) {
      warning("Columns 'Degree of Sep.' or 'Patristic Dist.' not found in trait_data.")
      return(NULL)
    }

    # Create the report table
    report_table <- trait_data |>
      dplyr::select('Species', 'Degree of Sep.', 'Patristic Dist.') |>
      dplyr::arrange('Patristic Dist.')

    # Render the data table
    DT::datatable(report_table,
                  extensions = 'Buttons',
                  options = list(
                    pageLength = 100,
                    dom = 'Bfrtip',
                    buttons = list(
                      list(
                        extend = 'csv',
                        text = 'Download CSV',
                        exportOptions = list(
                          modifier = list(page = 'all')
                        ),
                        filename = paste0("PhyloControl_distances_target_",
                                          gsub(' ','_',vals$targetSpecies),
                                          "_", Sys.Date()),
                        title = NULL
                      )
                    ),
                    autoWidth = TRUE
                  ))
  }, server = FALSE)

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## How to Files table ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  output$howto_files <- DT::renderDT({
    
    # Define the data frame
    howto_files_data <- data.frame(
      File = c("{study_group}.tre", "{study_group}_traits.csv", "{study_group}_default_target.txt",
               "{study_group}_occurrences.csv", "sdm/climatch_results", "sdm/maxent_results"),
      Tab = c("Phylogeny", "Phylogeny", "Phylogeny", "Map", "Model", "Model"),
      Requisite = c("Required", "Optional", "Optional", "Optional", "Optional", "Optional"),
      Description = c(
        "The phylogenetic tree data in the text-based Newick format. Can be created via the Quarto notebooks.",
        "Table of trait data, usually categorical, but not limited to, with a column for each trait. The first column should have the header Species_ and the rows should contain all the species in the tree as scientific names with underscores between the genus and species. All character names (column headers) and character states (variables in rows) must be unique. There can be blanks or NAs in the file. This file is manually created by the user.",
        "Text file defining the target species name to highlight in the app. If not present, the app will default to the first species in the phylogeny (alphabetically).",
        "Occurrence data with the latitude and longitude coordinates in decimal degrees. Minimum columns required are species (scientific name with space between genus and species), decimalLatitude, decimalLongitude, and country. This file should be created via the Quarto notebooks to ensure correct format.",
        "Species distribution modelling files using the CLIMATCH methods. Key files are the climatch_predict.grd files for each species modelled. Can be created via the Quarto notebooks.",
        "Species distribution modelling files using the MaxEnt methods. Key files are the maxent_predict.grd files for each species and maxent_thresholds.csv file. Can be created via the Quarto notebooks."
      ),
      stringsAsFactors = FALSE
    )
    
    # Render interactive DataTable
    DT::datatable(
      data     = howto_files_data,
      rownames = FALSE,
      options  = list(
        dom = 't',                # Table only, no search or pagination
        autoWidth = TRUE,          # Adjust column width automatically
        columnDefs = list(
          list(width = '250px', targets = 0)  # Set column width for first column (File)
        ),
        pageLength = 5             # Display 5 rows per page if pagination is enabled
      )
    )
    
  })
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  # 8. Download handlers ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## For exporting data in app ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$exportData <- downloadHandler(
    filename = function() {
      study_group <- names(species_vec)[as.numeric(input$species)]
      paste0(gsub(' ', '_', study_group),
             '_trait_data_', Sys.Date(), '.csv')
    },
    content = function(file) {
      prepCSV(traitData(),vals$list_nodes,file)
    }
  )

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## For exporting tree in app ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$exportTree <- downloadHandler(
    filename = function() {
      study_group <- names(species_vec)[as.numeric(input$species)]
      paste0(gsub(' ', '_', study_group),
             '_phylogeny_', Sys.Date(), '.tre')
    },
    content = function(file) {
      ape::write.tree(vals$mytree,file=file)
    }
  )

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## For exporting the displayed phylogeny and heatmaps as a PNG ----
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  output$exportPhylogenyImage <- downloadHandler(
    filename = function() {
      study_group <- names(species_vec)[as.numeric(input$species)]
      study_group <- gsub(' ', '_', study_group)
      target_parts <- strsplit(
        trimws(gsub('_', ' ', vals$targetSpecies)), '\\s+'
      )[[1]]
      genus <- target_parts[1]
      species <- if (length(target_parts) > 1L) {
        paste(target_parts[-1], collapse = '_')
      } else {
        genus
      }
      paste0(study_group, '_phylogeny_target_', genus, '_', species, '_',
             Sys.Date(), '.png')
    },
    content = function(file) {
      plots <- phylogeny_ggplots()
      n_heatmaps <- max(0L, length(plots) - 1L)
      heatmap_fraction <- 0.14
      panel_fractions <- c(1 - n_heatmaps * heatmap_fraction,
                           rep(heatmap_fraction, n_heatmaps))
      container_width <- session$clientData$output_ggtree_plot_width
      if (length(container_width) != 1L || !is.finite(container_width) || container_width <= 0) {
        container_width <- 1200
      }
      spacing <- input$tree_spacing
      if (is.null(spacing) || is.na(spacing)) spacing <- 1
      spacing <- max(0.5, spacing)
      image_scale <- 2
      image_width <- round(container_width * image_scale)
      image_height <- round(vals$plotHeight * spacing * image_scale)

      grDevices::png(file, width = image_width, height = image_height, res = 144)
      on.exit(grDevices::dev.off(), add = TRUE)
      combined_plot <- patchwork::wrap_plots(
        plots, nrow = 1, widths = panel_fractions
      ) + patchwork::plot_layout(guides = 'collect')
      combined_plot <- combined_plot & ggplot2::theme(
        legend.position = 'right',
        legend.justification = c(1, 1),
        legend.box = 'vertical',
        legend.box.just = 'left',
        legend.text = ggplot2::element_text(size = 9)
      )
      print(combined_plot)
    }
  )

}
