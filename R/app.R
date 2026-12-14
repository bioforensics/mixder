# -------------------------------------------------------------------------------------------------
# Copyright (c) 2024, DHS.
#
# This file is part of MixDeR and is licensed under the BSD license: see LICENSE.
#
# This software was prepared for the Department of Homeland Security (DHS) by the Battelle National
# Biodefense Institute, LLC (BNBI) as part of contract HSHQDC-15-C-00064 to manage and operate the
# National Biodefense Analysis and Countermeasures Center (NBACC), a Federally Funded Research and
# Development Center.
# -------------------------------------------------------------------------------------------------
#' @title Run MixDeR
#'
#' @export
#'
#' @import bslib
#' @import prompter
#' @import shiny
#' @import shinyFiles
#'
mixder = function() {
  ui = page_fluid(
    use_prompt(),
    tags$head(
      tags$style(
        HTML("[class*=hint--][aria-label]:after {
      white-space: pre;
    }")
        )
    ),
    # App title
    titlePanel("MixDeR: A Mixture Deconvolution Workflow for IGG"),
    tags$a(href = "https://bioforensics.github.io/mixder/", "For all available options, check out the MixDeR documentation", target = "_blank"),
    br(),
    navset_pill(
      selected = "Mixture Deconvolution - Basic Settings",
      nav_panel("Ancestry Prediction",
      sidebarPanel(width=15,
                  use_prompt(),
                  h5("Optional: Ancestry Prediction Tool using PCA. Use this tool to assist in predicting the ancestry of each contributor. The population-specific allele frequency file can then be used in the next mixture deconvolution step. See the above linked MixDeR documentation for more information."),

                  hr(),
                  uiOutput("numsamples_a"),
                  conditionalPanel(condition = "input.numsamples == 'Single Mixture'", uiOutput("ids_ancestry")),
                  conditionalPanel(condition = "input.numsamples == 'Multiple Mixtures'", uiOutput("sampleman_ancestry"), uiOutput("sampleman_text_a")),
                  hr(),
                  uiOutput("input_a"),
                  uiOutput("input_text_a"),
                  hr(),
                  strong("Please select one or both of the types of mixture deconvolution to perform:"),
                  uiOutput("analyses_a"),
                  conditionalPanel(condition = "input.cond == 1", uiOutput("refs_a"), uiOutput("ref_text_a"), uiOutput("ref_selector_a")),
                  hr(),
                  uiOutput("ancestry_snps_groups"),
                  hr(),
                  strong("Below are parameters for running the mixture deconvolution step:"),
                  uiOutput("sets_a"),
                  uiOutput("allele_thresh_a"),
                  uiOutput("ATs_a"),
                  uiOutput("minsnps_a"),
                  uiOutput("output_a"),
                  shinyjs::useShinyjs(),
                  actionButton("Submit_Ancestry", "Run Ancestry Prediction")
        )
      ),
      nav_panel("Mixture Deconvolution - Basic Settings",
        sidebarPanel(width=15,
          use_prompt(),
            checkboxInput("run_mixdeconv", tags$span("Run EFM Mixture Deconvolution?", tags$span(
              icon(
                name = "question-circle",
              )
            ) |>
              add_prompt(message = "Check box to run mixture deconvolution using EuroForMix.\nNot required if run previously using MixDeR.", position = "right")
            ), value = TRUE),
          em("If utilizing existing deconvolution data, please unselect and specify the folder containing this data below. If running mixture deconvolution, please provide the folder containing the mixture Sample Report(s) or TSV file."),
          br(),
          br(),
          uiOutput("input_md"),
          uiOutput("input_text_md"),
          hr(),
          uiOutput("numsamples_md"),
          conditionalPanel(condition = "input.numsamples == 'Single Mixture'", uiOutput("ids_mixde")),
          conditionalPanel(condition = "input.numsamples == 'Multiple Mixtures'", uiOutput("sampleman_mixde"), uiOutput("sampleman_text_md")),
          hr(),
          strong("Please select one or both of the types of mixture deconvolution to perform:"),
          uiOutput("analyses_md"),
          conditionalPanel(condition = "input.cond == 1 | input.method == 'Calculate Metrics'", uiOutput("refs_md"), uiOutput("ref_text_md")),
          conditionalPanel(condition = "input.cond == 1", uiOutput("ref_selector_md")),
          hr(),
          uiOutput("assay_choice"),
          conditionalPanel(condition = "input.assay_choice == 'Custom'", uiOutput("assay_GetFile"), uiOutput("assay_text")),
          hr(),
          strong("Mixture deconvolution parameters:"),
          conditionalPanel(condition = "input.run_mixdeconv == 1", uiOutput("sets_md")),
          conditionalPanel(condition = "input.run_mixdeconv == 1 & input.assay_choice == 'Kintelligence'", uiOutput("ATs_md")),
          conditionalPanel(condition = "input.run_mixdeconv == 1 & input.assay_choice == 'Custom'", uiOutput("ATs_c")),
          conditionalPanel(condition = "input.assay_choice == 'Kintelligence'", uiOutput("minsnps_md")),
          conditionalPanel(condition = "input.assay_choice == 'Custom'", uiOutput("minsnps_custom")),
          hr(),
          uiOutput("method"),
          hr(),
          uiOutput("probability"),
          conditionalPanel(condition = "input.method == 'Calculate Metrics' & input.probability == 'Individual Allele Probability'", uiOutput("selector")),
          conditionalPanel(condition = "input.method == 'Calculate Metrics' & input.probability == 'Individual Allele Probability'", uiOutput("metrics_A1"), uiOutput("metrics_A2"), uiOutput("filter_missing")),
          conditionalPanel(condition = "input.method == 'Calculate Metrics' & input.probability == 'Genotype Probability'", uiOutput("metrics_gt")),
          conditionalPanel(condition = "input.method == 'Create GEDmatch PRO Report' & input.assay_choice == 'Kintelligence' & input.probability == 'Individual Allele Probability'", uiOutput("allele_thresh_md"), uiOutput("filter_missing")),
          conditionalPanel(condition = "input.method == 'Create GEDmatch PRO Report' & input.assay_choice == 'Custom' & input.probability == 'Individual Allele Probability'", uiOutput("allele_thresh_custom"), uiOutput("filter_missing")),
          conditionalPanel(condition = "input.method == 'Create GEDmatch PRO Report' & input.probability == 'Genotype Probability'", uiOutput("gt_prob_report")),
          hr(),
          uiOutput("output_md"),
        shinyjs::useShinyjs(),
        actionButton("Submit_mixdecon", "Run Mixture Deconvolution")
        )
      ),
    nav_panel("MixDeR - AF Settings",
              sidebarPanel(width=15,
                           use_prompt(),
              em("Do not change if performing ancestry prediction, only for mixture deconvolution!"),
              conditionalPanel(condition = "input.twofreqs == 0", uiOutput("freqselect")),
                 checkboxInput("twofreqs", tags$span("Use Different Allele Frequency Files For Each Contributor?", tags$span(icon(
                   name = "question-circle",
                 )
                 ) |>
                   add_prompt(message = "Will allow user to select or upload different\nallele frequency data for each contributor.", position = "right")
                 ), value = FALSE),
              conditionalPanel(condition = "input.twofreqs == 1", uiOutput("freqselect_major_minor")),
              conditionalPanel(condition = "input.twofreqs == 0 & input.uploadfreq == 'Upload Custom'", uiOutput("freq_GetFile"), uiOutput("freq_text")),
              conditionalPanel(condition = "input.twofreqs == 1 & input.uploadfreq_major == 'Upload Custom'", uiOutput("freq_GetFile_major"), uiOutput("freq_text_major")),
              conditionalPanel(condition = "input.twofreqs == 1 & input.uploadfreq_minor == 'Upload Custom'", uiOutput("freq_GetFile_minor"), uiOutput("freq_text_minor")),
              )
    ),
    nav_panel("Advanced Settings",
              sidebarPanel(width=15,
                           use_prompt(),
              ),
              textInput("threads", tags$span("Number of Threads", tags$span(icon(
                name = "question-circle",

              )
              ) |>
                add_prompt(message = "Number of Threads per EFM run. The default is to use all available threads;\nthis is fine for running on a personal machine - if running a server/cluster, please set the appropriate number of threads or risk total takeover!\nAlso, please be mindful of the num of threads if utilizing parallelization (the below option).", position = "right")
              ), value="All Available"),
              checkboxInput("parallel", tags$span("Run SNP sets in parallel", tags$span(
                icon(
                  name = "question-circle",
                )
              ) |>
                add_prompt(message = "Checking this box will allow all designated SNP sets (bins) to run through EFM in parallel (i.e. at the same time).\nThis will significantly speed up analysis time but beware of the number of available cores!\nEFM will attempt to use as many cores as sets (i.e. 10 sets=10 cores, 100 sets=100 cores).\nAlso please be aware of how many threads have been specified- this is PER EFM run, therefore,\nif running in parallel, the threads will be per set. 10 sets with 10 threads each = 100 threads.", position = "right")
              ), value=FALSE)
            ),
    ),
    id="tab",
    mainPanel(width=15,
    textOutput("text")
  ),
)

# Define server
server = function(input, output, session) {
  numsamples = reactive({
    fluidRow(
    column(5,
           selectInput("numsamples", tags$span("Single or Multiple Mixtures?", tags$span(icon(
        name = "question-circle",
      )
      ) |>
        add_prompt(message = "Run a single sample or multiple samples.", position = "right")
      ), c("Single Mixture", "Multiple Mixtures"))
      )
    )
  })
  output$numsamples_a = output$numsamples_md = renderUI({ numsamples() })
  shared_ids = reactive({
    fluidRow(
      column(6,
       textInput("sampleid", tags$span("Sample ID", tags$span(
         icon(
           name = "question-circle",
         )
       ) |>
         add_prompt(message = "Sample ID for running a single mixture sample.\n Sample ID must be contained in the file name of the\nKintelligence Sample Report or the TSV file.\nThis is case-sensitive!", position = "right")
       ))
      ),
      column(6,
        textInput("replicateid", tags$span("Replicate ID (optional)", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "If providing a replicate sample, provide the ID.\nReplicate ID must be contained in the file name of the\nKintelligence Sample Report or the TSV file.\nThis is case-sensitive!", position = "right")
        ))
      )
    )
  })
  output$ids_ancestry = output$ids_mixde = renderUI({ shared_ids() })
  sample_GetFile = reactive({
    fluidRow(
      column(10,
             shinyFilesButton("sample_GetFile", "Select a Sample Manifest File", "Select a sample manifest", multiple = FALSE,
                     buttonType = "default", class = NULL), tags$span(icon(
                       name = "question-circle",
                     )
                     ) |>
      add_prompt(message = "A tab-delimited file containing the list of samples to run MixDeR.\nIt must contain two columns (SampleID and ReplicateID).\nEach row contains the ID of a single sample or the IDs of\nboth the sample and replicate.", position = "right"),
      ))
    })
  output$sampleman_ancestry = output$sampleman_mixde = renderUI({ sample_GetFile() })
  samplefile_text = reactive({
      textOutput("sample_file")
  })
  output$sampleman_text_a = output$sampleman_text_md = renderUI({ samplefile_text() })
  mix_input = reactive({
    fluidRow(
      column(10,
      shinyDirButton("kin_prefix", "Select folder containing mixture data", "Please select a folder containing mixture data", multiple = FALSE,
                   buttonType = "default", class = NULL), tags$span(icon(
                     name = "question-circle",
                   )
                   ) |>
      add_prompt(message = "Select a folder containing the Mixture Sample Reports or a TSV file containing mixture genotypes.", position = "right")
      ))
    })
  output$input_a = output$input_md = renderUI({ mix_input() })
  input_text = reactive({
    textOutput("kin_file")
  })
  output$input_text_a = output$input_text_md = renderUI({ input_text() })
  analyses = reactive({
    fluidRow(
      column(4,
             checkboxInput("uncond", tags$span("Unconditioned Analysis", tags$span(icon(
              name = "question-circle",
            )
            ) |>
              add_prompt(message = "An unconditioned analysis assumes no known contributor to the mixture and therefore\ndoes not require known genotypes to be provided.", position = "right")
            ), value = FALSE)
      ),
  column(3,
         checkboxInput("cond", tags$span("Conditioned Analysis", tags$span(icon(
          name = "question-circle",
        )
        ) |>
          add_prompt(message = "A conditioned analysis assumes a single known contributor to the mixture.\nUser will select which reference sample to condition on after providing\nthe Reference Sample Report Folder.", position = "right")
        ), value = FALSE)
      )
    )
  })
  output$analyses_a = output$analyses_md = renderUI({ analyses() })
  refspath = reactive({
    fluidRow(
      column(10,
             shinyDirButton("ref_GetFile", "Select Folder containing References" ,
                            title = "Please select a folder containing reference genotypes:", multiple = FALSE,
                            buttonType = "default", class = NULL),
             tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "A folder containing the reference genotypes in either\nthe UAS Sample Report format or in a CSV file (see README for specific formatting).\nIf both are present, MixDeR will use the CSV file.", position = "right")
      ))
  })
  output$refs_a = output$refs_md = renderUI({ refspath() })
  ref_text = reactive({
    textOutput("refs_file")
  })
  output$ref_text_a = output$ref_text_md = renderUI({ ref_text() })
  ref_selector = reactive({
    if (isTruthy(refs())) {
      sampleids = get_ids(refs())
      selectInput("ref_selector",
                  label = tags$span("Select Reference(s) to Condition on:", tags$span(
                    icon(
                      name = "question-circle",
                    )
                  ) |>
                    add_prompt(message = "Select one or more references to condition on.\nIf more than one selected, the mixture(s) will be\nconditioned on each reference separately.", position = "right")
                  ),
                  choices = sampleids, multiple = TRUE)
    }
  })
  output$ref_selector_a = output$ref_selector_md = renderUI({ ref_selector() })
  output$method = renderUI({
    fluidRow(
      column(5,
        selectInput("method", tags$span("Method to run after mixture deconvolution?", tags$span(icon(
        name = "question-circle",
      )
      ) |>
        add_prompt(message = "Optional- if selecting Calculate Metrics,\nmust include reference genotypes.", position = "right")
      ), c("", "Calculate Metrics", "Create GEDmatch PRO Report"))
      )
    )
  })
  output$assay_choice = renderUI({
    fluidRow(
      column(3,
        selectInput("assay_choice", tags$span("Select Assay", tags$span(icon(
          name = "question-circle",
        )
        ) |>
          add_prompt(message = "Select assay used to develop genotypes", position = "right")
        ), c("Kintelligence", "Custom"))
      )
    )
  })
  output$assay_GetFile = renderUI({
    fluidRow(column(5,shinyFilesButton("assay_GetFile", "Select a custom SNP positions file" ,
                                        title = "Select a custom SNP positions file", multiple = FALSE,
                                        buttonType = "default", class = NULL),
                    tags$span(
                      icon(
                        name = "question-circle",
                      )
                    ) |>
                      add_prompt(message = "File containing chromosomal locations for custom SNP panels.\nThis is not required if using the Kintelligence assay.\nColumns required: rsID, chromosome (e.g. 1, 2, 3,), and position (GRCh37).", position = "right")
    ))
  })
  output$assay_text = renderUI({
    textOutput("assay_file")
  })
  output$probability = renderUI({
    fluidRow(
      column(4,
             selectInput("probability", tags$span("Select Type of Probability", tags$span(icon(
               name = "question-circle",
             )
             ) |>
               add_prompt(message = "Select the type of probability used to filter genotypes", position = "right")
             ), c("Individual Allele Probability", "Genotype Probability"))
      )
    )
  })
  output$freq_GetFile = renderUI({
                fluidRow(column(6,shinyFilesButton("freq_GetFile", "Select an Allele Frequency file" ,
                     title = "Please select an allele frequency file:", multiple = FALSE,
                     buttonType = "default", class = NULL),
                             tags$span(
                       icon(
                         name = "question-circle",
                       )
                     ) |>
    add_prompt(message = "Allele frequency file.", position = "right")
                ))
    })
  output$freq_text = renderUI({
    textOutput("freq_file")
  })
  output$freq_GetFile_major = renderUI({
    fluidRow(column(10,shinyFilesButton("freq_GetFile_major", "Select an Allele Frequency file for the Major Contributor" ,
                                        title = "Please select an allele frequency file:", multiple = FALSE,
                                        buttonType = "default", class = NULL),
    ))
  })
  output$freq_text_major = renderUI({
    textOutput("freq_file_major")
  })
  output$freq_GetFile_minor = renderUI({
    fluidRow(column(10,shinyFilesButton("freq_GetFile_minor", "Select an Allele Frequency file for the Minor Contributor" ,
                                        title = "Please select an allele frequency file:", multiple = FALSE,
                                        buttonType = "default", class = NULL),
    ))
  })
  output$freq_text_minor = renderUI({
    textOutput("freq_file_minor")
  })
  output$ancestry_snps_groups = renderUI({
    fluidRow(
      column(6,
    selectInput("ancestry_snps", tags$span("SNPs to Use for Ancestry Prediction:", tags$span(icon(
      name = "question-circle")
    ) |>
      prompter::add_prompt(message = "Select whether to use all autosomal SNPs or only ancestry SNPs for ancestry prediction.\nWarning: using all SNPs may result in longer analysis time!", position = "right")
    ), c("Ancestry SNPs Only", "All Autosomal SNPs"))
    ),
      column(6,
    checkboxGroupInput("pcagroups", tags$span("Select Groups for Ancestry Prediction:", tags$span(
      icon(
        name = "question-circle",
      )
    ) |>
      add_prompt(message = "PCA plots are colored by the selected grouping to identify ancestry. Both may be selected.\nSubpopulations include 26 subgroups making up the stated superpopulations.", position = "right")
    ), choices = list("Superpopulations (AFR/AMR/EAS/EUR/SAS Only)", "Subpopulations"), selected = "Superpopulations (AFR/AMR/EAS/EUR/SAS Only)")
    )
  )
  })
  output$selector = renderUI({
    fluidRow(
      column(4,
              if (isTruthy(refs())) {
                sampleids = get_ids(refs())
                selectInput("major_selector",
                          label = tags$span("Select major contributor:", tags$span(
                            icon(
                              name = "question-circle",
                            )
                          ) |>
                            add_prompt(message = "When calculating metrics for an unconditioned analysis, the major contributor sample ID is required for calculating the genotyping accuracy.\nPlease select the correct sample from the Dropdown menu.", position = "right")
                          ),
                          choices = sampleids)
              }
        ),
      column(4,
              if (isTruthy(refs())) {
                sampleids = get_ids(refs())
                selectInput("minor_selector",
                          label = tags$span("Select minor contributor:",tags$span(
                            icon(
                              name = "question-circle",
                            )
                          ) |>
                            add_prompt(message = "When calculating metrics for an unconditioned analysis,\nthe minor contributor sample ID is required for calculating the genotyping accuracy.\nPlease select the correct sample from the Dropdown menu.", position = "right")
                          ),
                          choices = sampleids)
              }
      )
    )
  })
  sets = reactive({
    fluidRow(
      column(3,
             selectInput("algo", tags$span("Select Mix Decon Program:", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "Select the mixture deconvolution software program, either EuroForMix (EFM) or EFMmps.\nEFMmps more appropriate for larger SNP datasets.\nSee documentation for further details.", position = "right")
             ), choices = c("EFM", "EFMmps"), selected = "EFM")
      ),
      column(3,
             numericInput("sets", tags$span("Number of SNP Sets", tags$span(
        icon(
          name = "question-circle",
        )
      ) |>
        add_prompt(message = "The number of SNP sets a mixture SNP profile is divided into.\nThis tells MixDeR how many SNP files to process for each mixture.\nThe default is 10.", position = "right")
      ), value=10)
      ),
  column(4,
    checkboxInput("keep_bins", tags$span("Use Previously Created Sets, if Present?", tags$span(
      icon(
        name = "question-circle",
      )
    ) |>
      add_prompt(message = "Check to use previously created sets, if detected by MixDeR.\nOtherwise, will create new SNP sets (and files) and write over any existing files.", position = "right")
    ), value=TRUE)
  ))
  })
  output$sets_a = output$sets_md = renderUI({ sets() })
  ATs = reactive({
    fluidRow(
      column(4,
        numericInput("staticAT", tags$span("Static Analytical Threshold", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "The static analytical threshold indicates the minimum number of reads\nrequired to include a called allele it in the deconvolution at a particular SNP.\nThe default for Kintelligence data is 10 reads.", position = "right")
        ), value=10)
      ),
    column(4,
      numericInput("dynamicAT", tags$span("Dynamic Analytical Threshold", tags$span(
        icon(
          name = "question-circle",
        )
      ) |>
        add_prompt(message = "The dynamic analytical thresholds indicates the percentage of number of total reads\nto set the minimum number of reads required to include a called allele it in\nthe deconvolution at a particular SNP.\nFor example, if a SNP has 100 total reads, a 10% dynamic AT would require an allele\nto have at least 10 reads to be included.", position = "right")
      ), value=0.015)
    )
    )
  })
  output$ATs_a = output$ATs_md = renderUI({ ATs() })
  output$ATs_c = renderUI({
    fluidRow(
      column(4,
             numericInput("staticAT_c", tags$span("Static Analytical Threshold", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "The static analytical threshold indicates the minimum number of reads\nrequired to include a called allele it in the deconvolution at a particular SNP.\nFor custom datasets, the default is 1 read.", position = "right")
             ), value=1)
      ),
      column(4,
             numericInput("dynamicAT_c", tags$span("Dynamic Analytical Threshold", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "The dynamic analytical thresholds indicates the percentage of number of total reads\nto set the minimum number of reads required to include a called allele it in\nthe deconvolution at a particular SNP.\nFor example, if a SNP has 100 total reads, a 10% dynamic AT would require an allele\nto have at least 10 reads to be included.\nThe default for custom datasets is 0.", position = "right")
             ), value=0)
      )
    )
  })
  output$freqselect = renderUI({
    fluidRow(
      column(4,
        selectInput("uploadfreq", tags$span("Select Allele Frequency Data", tags$span(icon(
          name = "question-circle",
        )
        ) |>
          add_prompt(message = "Select allele frequency data.\nOptions are global population datasets (1000G Phase 3 or gnomAD v4),\nindividual superpopulation 1000G (AFR,AMR,EAS,EUR,SAS) datasets\nor upload your own file.\nSee README for more details.", position = "right")
        ), choices = c("Global - 1000G", "Global - gnomAD", "AFR - 1000G", "AMR - 1000G", "EAS - 1000G", "EUR - 1000G", "SAS - 1000G", "Upload Custom"))
      )
    )
  })
  output$freqselect_major_minor = renderUI({
    fluidRow(
      column(3,
        selectInput("uploadfreq_major", tags$span("Select Allele Frequency Data for the Major Contributor", tags$span(icon(
          name = "question-circle",
        )
        ) |>
          add_prompt(message = "Select allele frequency data for the major contributor.\nOptions are global population datasets (1000G Phase 3 or gnomAD v4),\nindividual superpopulation 1000G (AFR,AMR,EAS,EUR,SAS) datasets,\nor upload your own file.\nSee README for more details.", position = "right")
        ), choices = c("Global - 1000G", "Global - gnomAD", "AFR - 1000G", "AMR - 1000G", "EAS - 1000G", "EUR - 1000G", "SAS - 1000G", "Upload Custom"))
      ),
      column(3,
          selectInput("uploadfreq_minor", tags$span("Select Allele Frequency Data for the Minor Contributor", tags$span(icon(
            name = "question-circle",
          )
          ) |>
            add_prompt(message = "Select allele frequency data for the minor contributor.\nOptions are global population datasets (1000G Phase 3 or gnomAD v4),\nindividual superpopulation 1000G (AFR,AMR,EAS,EUR,SAS) datasets,\nor upload your own file.\nSee README for more details.", position = "right")
          ), choices = c("Global - 1000G", "Global - gnomAD", "AFR - 1000G", "AMR - 1000G", "EAS - 1000G", "EUR - 1000G", "SAS - 1000G","Upload Custom"))
        )
      )
  })
  allele_thresh = reactive({
    fluidRow(
      column(4,
        numericInput("A1_threshold", tags$span("Allele 1 Probability Threshold", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "This sets the allele 1 probability threshold for creating the GEDmatch PRO report.\nAny SNP with an allele 1 probability below the threshold will be removed from the report.", position = "right")
        ), value=0.99, min = 0, max = 1)
      ),
        column(4,
          numericInput("A2_threshold", tags$span("Allele 2 Probability Threshold", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "This sets the allele 2 probability threshold for creating the GEDmatch PRO report.\nAny SNP with an allele 2 probability below the threshold will be removed from the report.", position = "right")
        ), value=0.60, min = 0, max = 1)
    ),
    column(4,
           checkboxInput("min_cont_prob", tags$span("Apply Allele 1 Probability Threshold to Minor Contributor", tags$span(
             icon(
               name = "question-circle",
             )
           ) |>
             add_prompt(message = "By default, the SNP profile for the minor contributor contains the\nspecified minimum number of SNPs (i.e. the top 6,000 SNPs ordered by allele 1 probability).\nThis will instead apply the allele 1 probability threshold for the\ncreated SNP profile for the minor contributor, assuming a SNP profile can be generated\nthat meets the specified minimum number of SNPs.", position = "right")
           )))
    )
  })
  output$allele_thresh_a = output$allele_thresh_md = renderUI({ allele_thresh() })
  output$allele_thresh_custom = renderUI({
    fluidRow(
      column(4,
             numericInput("A1_threshold_c", tags$span("Allele 1 Probability Threshold", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "This sets the allele 1 probability threshold for creating the GEDmatch PRO report.\nAny SNP with an allele 1 probability below the threshold will be removed from the report.", position = "right")
             ), value=0, min = 0, max = 1)
      ),
      column(4,
             numericInput("A2_threshold_c", tags$span("Allele 2 Probability Threshold", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "This sets the allele 2 probability threshold for creating the GEDmatch PRO report.\nAny SNP with an allele 2 probability below the threshold will be removed from the report.", position = "right")
             ), value=0, min = 0, max = 1)
      ),
      column(4,
             checkboxInput("min_cont_prob_c", tags$span("Apply Allele 1 Probability Threshold to Minor Contributor", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "By default, the SNP profile for the minor contributor contains the\nspecified minimum number of SNPs (i.e. the top 6,000 SNPs ordered by allele 1 probability).\nThis will instead apply the allele 1 probability threshold for the\ncreated SNP profile for the minor contributor, assuming a SNP profile can be generated\nthat meets the specified minimum number of SNPs.", position = "right")
             ), value=TRUE))
    )
  })
  output$filter_missing = renderUI({
    checkboxInput("filter_missing", tags$span("Remove SNPs If Missing Either Allele?", tags$span(
      icon(
        name = "question-circle",
      )
    ) |>
      add_prompt(message = "This will remove a SNP if either of its alleles are missing.\nIf not checked, a SNP will be removed if allele 1 is missing\nor will report the SNP as homozygous for allele 1 if allele 2 is missing.", position = "right")
    ))
  })
  output$gt_prob_report = renderUI({
    numericInput("gt_prob_report", tags$span("Genotype probability threshold for generating genotypes", tags$span(
      icon(
        name = "question-circle",
      )
    ) |>
      add_prompt(message = "Genotype probability threshold used to generate genotypes for the final database report.", position = "right")
    ), value=0, min = 0, max = 1)
  })
  output$metrics_gt = renderUI({
    fluidRow(
      column(5,
             numericInput("gt_threshmin_metrics", tags$span("Minimum Genotype Probability Threshold", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "When calculating metrics, a range of genotype probability thresholds\ncan be used to calculate the metrics at each genotype probability thresholds.\nThis sets the minimum genotype probability threshold.\nThe threshold increases in increments of 0.01.", position = "right")
             ), value=0, min = 0, max = 1)
      ),
      column(5,
             numericInput("gt_threshmax_metrics", tags$span("Maximum Genotype Probability Threshold", tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "When calculating metrics, a range of genotype probability thresholds\ncan be used to calculate the metrics at each genotype probability thresholds.\nThis sets the maximum genotype probability threshold.\nThe threshold increases in increments of 0.01.", position = "right")
             ), value=1, min = 0, max = 1)
      ))
  })
  output$metrics_A1 = renderUI({
    fluidRow(
      column(5,
        numericInput("A1_threshmin_metrics", tags$span("Minimum Allele 1 Probability Threshold", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "When calculating metrics, a range of allele 1 probability thresholds\ncan be used to calculate the metrics at each combination of\nallele 1 and allele 2 probability thresholds.\nThis sets the minimum allele 1 probability threshold.\nThe threshold increases in increments of 0.01.", position = "right")
        ), value=0, min = 0, max = 1)
      ),
      column(5,
        numericInput("A1_threshmax_metrics", tags$span("Maximum Allele 1 Probability Threshold", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "When calculating metrics, a range of allele 1 probability thresholds\ncan be used to calculate the metrics at each combination of\nallele 1 and allele 2 probability thresholds.\nThis sets the maximum allele 1 probability threshold.\nThe threshold increases in increments of 0.01.", position = "right")
        ), value=1, min = 0, max = 1)
      ))
    })
  output$metrics_A2 = renderUI({
    fluidRow(
      column(5,
        numericInput("A2_threshmin_metrics", tags$span("Minimum Allele 2 Probability Threshold",  tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "When calculating metrics, a range of allele 2 probability thresholds\ncan be used to calculate the metrics at each combination of allele 1 and allele 2 probability thresholds.\nThis sets the minimum allele 2 probability threshold.\nThe threshold increases in increments of 0.01.", position = "right")
        ), value=0, min = 0, max = 1)
      ),
      column(5,
        numericInput("A2_threshmax_metrics", tags$span("Maximum Allele 2 Probability Threshold", tags$span(
          icon(
            name = "question-circle",
          )
        ) |>
          add_prompt(message = "When calculating metrics, a range of allele 2 probability thresholds\ncan be used to calculate the metrics at each combination of allele 1 and allele 2 probability thresholds.\nThis sets the maximum allele 2 probability threshold.\nThe threshold increases in increments of 0.01.", position = "right")
        ), value=1, min = 0, max = 1)
      ))
  })

  minsnps = reactive({
    fluidRow(
      column(4,
        numericInput("minimum_snps", tags$span("Minimum Number of SNPs",  tags$span(
        icon(
          name = "question-circle",
        )
      ) |>
        add_prompt(message = "The minimum number of SNPs to retain either for\ncalculating metrics or for creating the GEDmatch PRO report.", position = "right")
      ), value=6000)
    ))
  })
  output$minsnps_a = output$minsnps_md = renderUI({ minsnps() })

  output$minsnps_custom = renderUI({
    fluidRow(
      column(4,
             numericInput("minimum_snps_c", tags$span("Minimum Number of SNPs",  tags$span(
               icon(
                 name = "question-circle",
               )
             ) |>
               add_prompt(message = "The minimum number of SNPs to retain either for\ncalculating metrics or for creating the GEDmatch PRO report.", position = "right")
             ), value=0)
      ))
  })

  outputdirpath = reactive({
    fluidRow(
      column(4,
        textInput("output", tags$span("Output Folder Name", tags$span(icon(
        name = "question-circle",
      )
      ) |>
        add_prompt(message = "This folder will be created in the specified SNP files folder to store generated output.\nIf not running EFM, it is required to specify the name of the folder containing previously generated EFM output.", position = "right")
      ), "output")
    ))
  })
  output$output_a = output$output_md = renderUI({ outputdirpath() })

  #volumes = getVolumes()
  ## sample file
  roots = c(home="~", wd=".")
  shinyFileChoose(input, "sample_GetFile", roots=roots, session=session, defaultRoot="home")
  samplefile = reactive({parseFilePaths(roots, input$sample_GetFile)})
  if(!is.null(samplefile)){
    observe({
      output$sample_file = renderText({as.character(samplefile()$datapath)})
    })
  }

  ## freq files
  shinyFileChoose(input, "freq_GetFile", roots=roots, session=session, defaultRoot="home")
  freq = reactive({parseFilePaths(roots, input$freq_GetFile)})
  if (!is.null(freq)) {
    observe({
      output$freq_file = renderText({as.character(freq()$datapath)})
    })
  }

  shinyFileChoose(input, "freq_GetFile_major", roots=roots, session=session, defaultRoot="home")
  freq_major = reactive({parseFilePaths(roots, input$freq_GetFile_major)})
  if (!is.null(freq_major)) {
    observe({
      output$freq_file_major = renderText({as.character(freq_major()$datapath)})
    })
  }

  shinyFileChoose(input, "freq_GetFile_minor", roots=roots, session=session, defaultRoot="home")
  freq_minor = reactive({parseFilePaths(roots, input$freq_GetFile_minor)})
  if (!is.null(freq_minor)) {
    observe({
      output$freq_file_minor = renderText({as.character(freq_minor()$datapath)})
    })
  }

  shinyFileChoose(input, "assay_GetFile", roots=roots, session=session, defaultRoot="home")
  assay = reactive({parseFilePaths(roots, input$assay_GetFile)})
  if (!is.null(assay)) {
    observe({
      output$assay_file = renderText({as.character(assay()$datapath)})
    })
  }

  ## refs
  shinyDirChoose(input, "ref_GetFile", roots=roots, session=session, defaultRoot="home")
  refs = reactive({parseDirPath(roots, input$ref_GetFile)})
  if (!is.null(refs)) {
    observe({
      output$refs_file = renderText({as.character(refs())})
    })
  }

  shinyDirChoose(input, "kin_prefix", roots=roots, session=session, defaultRoot="home")
  kin_inpath = reactive({parseDirPath(roots, input$kin_prefix)})
  observe({
    if(!is.null(kin_inpath)){
      output$kin_file = renderText({as.character(kin_inpath())})
    }
  })

  observeEvent(input$Submit_Ancestry, {
    if (!isTruthy(samplefile()$datapath) & input$numsamples == "Multiple Mixtures") {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide a sample manifest before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (!isTruthy(input$sampleid) & input$numsamples == "Single Mixture") {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide a sample ID before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (!isTruthy(kin_inpath())) {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide a folder containing mixture data (Kintelligence Sample Reports or a .tsv file of genotypes).",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (!isTruthy(input$cond) & !isTruthy(input$uncond)) {
      showModal(modalDialog(
        title = "Input Error",
        "Please select either an Unconditioned or Conditioned analysis (or both!) before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if(input$threads != "All Available" & !is.numeric(input$threads)) {
      showModal(modalDialog(
        title = "Incorrect Threads count entered",
        "Please enter a numeric value for the number of threads (i.e. 10, 50).",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else {
      if (isTruthy(refs())) {
        withProgress(message = "Loading References", value = 0, {
          if (file.exists(glue("{refs()}/EFM_references.rda"))) {
            load(glue("{refs()}/EFM_references.rda"))
          } else {
            if (!file.exists(glue("{refs()}/EFM_references.csv"))) {
              refData = convert_table_to_list(data.frame(processing_ref_sample_reports(refs())))
            } else {
              refsdf = data.frame(fread(glue("{refs()}/EFM_references.csv")))
              refData = convert_table_to_list(refsdf)
            }
            save(refData, file=glue("{refs()}/EFM_references.rda"))
          }
        })
      } else {
        refData = NULL
      }
      date = glue("{Sys.Date()}_{format(Sys.time(), '%H_%M_%S')}")
      threads = ifelse(input$threads == "All Available", 0, input$threads)
      withProgress(message = "Loading Allele Frequency Data", value = 0, {
        popFreq = load_freq(FALSE, "Global - 1000G", FALSE, FALSE)
      })
      snp_positions = mixder::kintelligence_snp_positions
      out_path = glue("{kin_inpath()}/snp_sets/{input$output}/")
      if (isTruthy(samplefile()$datapath)) {
        sample_list = suppressWarnings(euroformix::tableReader(samplefile()$datapath))
        create_config(date, FALSE, "Global - 1000G", NULL, NULL, refs(), samplefile()$datapath, input$sampleid, input$replicateid, out_path, TRUE, input$algo, input$uncond, input$ref_selector, "", input$sets, kin_inpath(), input$dynamicAT, input$staticAT, input$minimum_snps, input$A1_threshold, input$A2_threshold, NULL, NULL, NULL, NULL, NULL, NULL, input$filter_missing, TRUE, input$ancestry_snps, input$pcagroups, "Kintelligence", NULL)
        withProgress(message = "Running Samples", value = 0, {
          n = nrow(sample_list)
          for (row in 1:n) {
            id = sample_list[row, 1]
            if (ncol(sample_list)>1) {
              replicate_id = ifelse(is.na(sample_list[row, 2]), "", sample_list[row, 2])
            } else {
              replicate_id = ""
            }
            incProgress((row-1)/n, detail = glue("On Sample {row} of {n}"))
            withCallingHandlers({
              shinyjs::html(id = "text", html = "")
              run_workflow(date, id, replicate_id, FALSE, popFreq, refData, refs(), out_path, TRUE, input$algo, input$uncond, input$ref_selector, method, input$sets, kin_inpath(), input$dynamicAT, input$staticAT, input$minimum_snps, input$A1_threshold, input$A2_threshold, NULL, NULL, NULL, NULL, NULL, NULL, input$min_cont_prob, input$keep_bins, input$filter_missing, TRUE, input$ancestry_snps, input$pcagroups, input$assay_choice, snp_positions, threads, input$parallel)
            },
            message = function(m) {
              shinyjs::html(id = "text", html = m$message, add = TRUE)
            })
          }
        })
      } else if (isTruthy(input$sampleid)) {
        repid = ifelse(isTruthy(input$replicateid), input$replicateid, "")
        create_config(date, FALSE, "Global - 1000G", NULL, NULL, refs(), samplefile()$datapath, input$sampleid, repid, out_path, TRUE, input$algo, input$uncond, input$ref_selector, "", input$sets, kin_inpath(), input$dynamicAT, input$staticAT, input$minimum_snps, input$A1_threshold, input$A2_threshold, NULL, NULL, NULL, NULL, NULL, NULL, input$filter_missing, TRUE, input$ancestry_snps, input$pcagroups, "Kintelligence", NULL)
        withProgress(message = "Running Sample", value = 0, {
          withCallingHandlers({
            shinyjs::html(id = "text", html = "")
            run_workflow(date, input$sampleid, repid, FALSE, popFreq, refData, refs(), out_path, TRUE, input$algo, input$uncond, input$ref_selector, input$method, input$sets, kin_inpath(), input$dynamicAT, input$staticAT, input$minimum_snps, input$A1_threshold, input$A2_threshold, NULL, NULL, NULL, NULL, NULL, NULL, input$min_cont_prob, input$keep_bins, input$filter_missing, TRUE, input$ancestry_snps, input$pcagroups, "Kintelligence", snp_positions, threads, input$parallel)
          },
          message = function(m) {
            shinyjs::html(id = "text", html = m$message, add = TRUE)
          })
        })
      }
    }
  })

## Check all settings/files are appropriate and run MixDeR
  observeEvent(input$Submit_mixdecon, {
    method = ifelse(isTruthy(input$method), input$method, "")
    freqsingle = ifelse(isTruthy(input$uploadfreq), input$uploadfreq, "Global - 1000G")
    freqmaj = ifelse(isTruthy(input$uploadfreq_major), input$uploadfreq_major, "Global - 1000G")
    freqmin = ifelse(isTruthy(input$uploadfreq_minor), input$uploadfreq_minor, "Global - 1000G")
    if (!isTruthy(samplefile()$datapath) & input$numsamples == "Multiple Mixtures") {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide a sample manifest before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (!isTruthy(input$sampleid) & input$numsamples == "Single Mixture") {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide a sample ID before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (!isTruthy(kin_inpath())) {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide a folder containing mixture data (Kintelligence Sample Reports or a .tsv file of genotypes).",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (!isTruthy(input$cond) & !isTruthy(input$uncond)) {
      showModal(modalDialog(
        title = "Input Error",
        "Please select either an Unconditioned or Conditioned analysis (or both!) before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (input$assay_choice=="Custom" & !isTruthy(assay()$datapath)) {
      showModal(modalDialog(
        title = "Missing Input",
        "When running a custom SNP panel, please provide the SNP positions file.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if ((input$method == "Calculate Metrics" | isTruthy(input$cond)) & !isTruthy(refs())) {
      showModal(modalDialog(
        title = "Missing Input",
        "Please provide reference genotypes (button below the selection of unconditioned/conditioned analyses) before proceeding.",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (input$threads != "All Available" & !is.numeric(input$threads)) {
      showModal(modalDialog(
        title = "Incorrect Threads count entered",
        "Please enter a numeric value for the number of threads (i.e. 10, 50).",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else if (isTruthy(input$run_mixdeconv) & (input$assay_choice == "Custom" & ((!isTruthy(input$twofreq) & freqsingle != "Upload Custom") | (isTruthy(input$twofreq) & freqmaj != "Upload Custom" & freqmin != "Upload Custom")))) {
      showModal(modalDialog(
        title = "Incorrect allele frequency data",
        "Please upload custom allele frequency file!",
        easyClose = TRUE,
        footer = modalButton("Dismiss")
      ))
    } else {
      if (isTruthy(refs())) {
        withProgress(message = "Loading References", value = 0, {
          if (file.exists(glue("{refs()}/EFM_references.rda"))) {
            load(glue("{refs()}/EFM_references.rda"))
          } else {
            if (!file.exists(glue("{refs()}/EFM_references.csv"))) {
              refData = convert_table_to_list(data.frame(processing_ref_sample_reports(refs())))
            } else {
              refsdf = data.frame(fread(glue("{refs()}/EFM_references.csv")))
              refData = convert_table_to_list(refsdf)
            }
            save(refData, file=glue("{refs()}/EFM_references.rda"))
          }
        })
      } else {
        refData = NULL
      }
      date = glue("{Sys.Date()}_{format(Sys.time(), '%H_%M_%S')}")
      threads = ifelse(input$threads == "All Available", 0, input$threads)
      withProgress(message = "Loading Allele Frequency Data", value = 0, {
        freq_both = ifelse(!isTruthy(freq()$datapath), freqsingle, freq()$datapath)
        freq_major = ifelse(isTruthy(input$uploadfreq_major) & !isTruthy(freq_major()$datapath), input$uploadfreq_major, ifelse(isTruthy(freq_major()$datapath), freq_major()$datapath,""))
        freq_minor = ifelse(isTruthy(input$uploadfreq_major) & !isTruthy(freq_minor()$datapath), input$uploadfreq_minor, ifelse(isTruthy(freq_minor()$datapath), freq_minor()$datapath, ""))
        popFreq = load_freq(input$twofreqs, freq_both, freq_major, freq_minor)
      })
      if (isTruthy(assay()$datapath)) {
        snp_positions = read.table(assay()$datapath, sep="\t", header=T)
      } else {
        snp_positions = mixder::kintelligence_snp_positions
      }
      if (input$run_mixdeconv) {
        dynamicat = ifelse(input$assay_choice == "Kintelligence", input$dynamicAT, input$dynamicAT_c)
        staticat = ifelse(input$assay_choice == "Kintelligence", input$staticAT, input$staticAT_c)
      }
      min_snps = ifelse(input$assay_choice == "Kintelligence", input$minimum_snps, input$minimum_snps_c)
      if (method == "Create GEDmatch PRO Report") {
        if (input$probability == "Individual Allele Probability") {
          mincontprob = ifelse(input$assay_choice == "Kintelligence", input$min_cont_prob, input$min_cont_prob_c)
          A1_thresh = ifelse(input$assay_choice == "Kintelligence", input$A1_threshold, input$A1_threshold_c)
          A2_thresh = ifelse(input$assay_choice == "Kintelligence", input$A2_threshold, input$A2_threshold_c)
          gt_thresh = gt_min = NULL
        } else {
          A1_thresh = A2_thresh = gt_min = NULL
          gt_thresh = input$gt_prob_report
        }
      } else if (method == "Calculate Metrics") {
        if (input$probability == "Genotype Probability") {
          A1_min = A1_max = A2_min = A2_max = NULL
          gt_min = input$gt_threshmin_metrics
          gt_max = input$gt_threshmax_metrics
        } else {
          A1_mix = input$A1_threshmin_metrics
          A1_max = input$A1_threshmax_metrics
          A2_min = input$A2_threshmin_metrics
          A2_max = input$A2_threshmax_metrics
          gt_min = gt_max = NULL
        }
      }
      out_path = glue("{kin_inpath()}/snp_sets/{input$output}/")
      if (isTruthy(samplefile()$datapath)) {
        sample_list = suppressWarnings(euroformix::tableReader(samplefile()$datapath))
        create_config(date, input$twofreqs, freq_both, freq_major, freq_minor, refs(), samplefile()$datapath, input$sampleid, input$replicateid, out_path, input$run_mixdeconv, input$algo, input$uncond, input$ref_selector, input$method, input$sets, kin_inpath(), dynamicat, staticat, input$probability, gt_thresh, min_snps, A1_thresh, A2_thresh, A1_min, A1_max, A2_min, A2_max, gt_min, gt_max, input$major_selector, input$minor_selector, input$filter_missing, FALSE, NULL, NULL, input$assay_choice, assay()$datapath)
        withProgress(message = "Running Samples - Scroll down for output!", value = 0, {
          n = nrow(sample_list)
          for (row in 1:n) {
            id = sample_list[row, 1]
            if (ncol(sample_list)>1) {
              replicate_id = ifelse(is.na(sample_list[row, 2]), "", sample_list[row, 2])
            } else {
              replicate_id = ""
            }
            incProgress((row-1)/n, detail = glue("On Sample {row} of {n}"))
              withCallingHandlers({
                shinyjs::html(id = "text", html = "")
                run_workflow(date, id, replicate_id, input$twofreqs, popFreq, refData, refs(), out_path, input$run_mixdeconv, input$algo, input$uncond, input$ref_selector, input$method, input$sets, kin_inpath(),  dynamicat, staticat, input$probability, gt_thresh, min_snps, A1_thresh, A2_thresh, A1_min, A1_max, A2_min, A2_max, gt_min, gt_max, input$major_selector, input$minor_selector, mincontprob, input$keep_bins, input$filter_missing, FALSE, NULL, NULL, input$assay_choice, snp_positions, threads, input$parallel)
              },
              message = function(m) {
                shinyjs::html(id = "text", html = m$message, add = TRUE)
              })
          }
        })
      } else if (isTruthy(input$sampleid)) {
        repid = ifelse(isTruthy(input$replicateid), input$replicateid, "")
        create_config(date, input$twofreqs, freq_both, freq_major, freq_minor, refs(), samplefile()$datapath, input$sampleid, repid, out_path, input$run_mixdeconv, input$algo, input$uncond, input$ref_selector, input$method, input$sets, kin_inpath(),  dynamicat, staticat, input$probability, gt_thresh, min_snps, A1_thresh, A2_thresh, A1_min, A1_max, A2_min, A2_max, gt_min, gt_max, input$major_selector, input$minor_selector, input$filter_missing, FALSE, NULL, NULL, input$assay_choice, assay()$datapath)
        withProgress(message = "Running Sample - Scroll down for output!", value = 0, {
          withCallingHandlers({
            shinyjs::html(id = "text", html = "")
            run_workflow(date, input$sampleid, repid, input$twofreqs, popFreq, refData, refs(), out_path, input$run_mixdeconv, input$algo, input$uncond, input$ref_selector, input$method, input$sets, kin_inpath(),  dynamicat, staticat, input$probability, gt_thresh, min_snps, A1_thresh, A2_thresh, A1_min, A1_max, A2_min, A2_max, gt_min, gt_max, input$major_selector, input$minor_selector, mincontprob, input$keep_bins, input$filter_missing, FALSE, NULL, NULL, input$assay_choice, snp_positions, threads, input$parallel)
          },
          message = function(m) {
            shinyjs::html(id = "text", html = m$message, add = TRUE)
          })
        })
      }
    }
  })
}


# Run the application
shinyApp(ui = ui, server = server)
}
