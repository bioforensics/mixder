# -------------------------------------------------------------------------------------------------
# Copyright (c) 2026, DHS.
#
# This file is part of MixDeR and is licensed under the BSD license: see LICENSE.
#
# This software was prepared for the Department of Homeland Security (DHS) by the Battelle National
# Biodefense Institute, LLC (BNBI) as part of contract HSHQDC-15-C-00064 to manage and operate the
# National Biodefense Analysis and Countermeasures Center (NBACC), a Federally Funded Research and
# Development Center.
# -------------------------------------------------------------------------------------------------
#' Convert table to list
#'
#' @param input table
#'
#' @returns list of table
#' @export
#'
#' @import data.table
#'
convert_table_to_list = function(table) {
  data.table::setDT(table)
  colname = colnames(table)

  lind = grep("marker", tolower(colname), fixed=TRUE)
  if(length(lind) == 0) lind = grep("loc", tolower(colname), fixed=TRUE)

  sind = grep("sample", tolower(colname), fixed=TRUE)
  if(length(sind) > 1) sind = sind[grep("name", tolower(colname[sind]), fixed=TRUE)]

  A_ind = grep("allele", tolower(colname), fixed=TRUE)
  H_ind = grep("height", tolower(colname), fixed=TRUE)

  sample_col = colname[sind]
  marker_col = colname[lind]
  allele_cols = colname[A_ind]
  height_cols = colname[H_ind]

  working_dt = data.table::copy(table[, c(sample_col, marker_col, allele_cols, height_cols), with = FALSE])
  data.table::setnames(working_dt, c("Sample", "Marker", allele_cols, height_cols))

  working_dt[, Marker := toupper(Marker)]
  working_dt[Marker == "N29INSA", Marker := "N29insA"]
  working_dt[Marker == "RS201326893_Y152OCH", Marker := "rs201326893_Y152OCH"]

  melted_alleles = data.table::melt(working_dt,
                                    id.vars = c("Sample", "Marker"),
                                    measure.vars = allele_cols,
                                    value.name = "adata")

  if (length(height_cols) > 0) {
    melted_heights = data.table::melt(working_dt,
                                      id.vars = c("Sample", "Marker"),
                                      measure.vars = height_cols,
                                      value.name = "hdata")

    aggregated = melted_alleles[, .(adata = list(adata)), by = .(Sample, Marker)]
    height_agg = melted_heights[, .(hdata = list(hdata)), by = .(Sample, Marker)]
    aggregated[height_agg, hdata := i.hdata, on = .(Sample, Marker)]
  } else {
    aggregated = melted_alleles[, .(adata = list(adata)), by = .(Sample, Marker)]
  }

  outL = split(aggregated, by = "Sample", keep.by = FALSE)
  outL = lapply(outL, function(sample_dt) {
    split(sample_dt, by = "Marker", keep.by = FALSE)
  })

  outL = lapply(outL, function(sample_list) {
    lapply(sample_list, function(marker_dt) {
      res = list(adata = marker_dt$adata[[1]])
      if ("hdata" %in% names(marker_dt)) {
        res$hdata = marker_dt$hdata[[1]]
      }
      return(res)
    })
  })
  return(outL)
}
