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
#' @title Compiling metrics for the range of allele 1 and allele 2 probablity thresholds
#'
#' @param x Data frame of allele probabilities and genotype calls
#' @param ref Data frame of reference genotypes
#' @param minimum_snps Minimum number of SNPs required
#' @param A1min Minimum value of allele 1 probability threshold
#' @param A1max Maximum value of allele 1 probability threshold
#' @param A2min Minimum value of allele 2 probability threshold
#' @param A2max Maximum value of allele 2 probability threshold
#' @param filter_missing TRUE/FALSE to filter SNPs with missing allele 2 values
#'
#' @return List of data frames compiled using the min/max values of the allele probability thresholds and the minimum number of SNPs
#' @export
#'
#' @importFrom stats setNames
compile_metrics = function(x, ref, minimum_snps, A1min, A1max, A2min, A2max, gtmin, gtmax, filter_missing) {
  if (isTruthy(gtmin)) {
    if (gtmax < gtmin) {
      stop("Genotype probability range not entered correctly. Please re-run!")
    }
    #ref$ref_geno = paste0(ref$A1_order,ref$A2_order)
    final_list = list()
    final_list_min = list()
    gt_seq = round(seq(gtmin, gtmax, 0.01), 2)
    for (j in gt_seq) {
      message(paste0("Genotype Probability Threshold: ", j, "<br/>"))
      t = NULL
      new_row = calc_metrics(x, j, t, ref, minimum_snps, filter_missing)
      if (!is.null(new_row)) {
        final_list[[length(final_list) + 1]] = new_row
      }
      if (minimum_snps > 0) {
        new_row_min = calc_metrics(x, "Min", j, ref, minimum_snps, filter_missing)
        final_list_min[[length(final_list_min) + 1]] = new_row_min
      }
    }
    col_names = c("GT_Cutoff", "Total_SNPs", "N_noref", "SNPs_Tested", "N_Geno_Correct", "Genotype_Accuracy", "Heterozygosity")
  } else {
    if (A1max < A1min | A2max < A2min) {
      stop("Allele ranges not entered correctly. Please re-run!")
    }
    ref$ref_geno = paste0(ref$A1_order,ref$A2_order)
    final_list = list()
    final_list_min = list()
    a1_seq = round(seq(A1min, A1max, 0.01), 2)
    a2_seq = round(seq(A2min, A2max, 0.01), 2)
    for (t in a2_seq) {
      message(paste0("Allele Probability Threshold: ", t, "<br/>"))
      for (j in a1_seq) {
        new_row = calc_metrics(x, j, t, ref, minimum_snps, filter_missing)
        if (!is.null(new_row)) {
          final_list[[length(final_list) + 1]] = new_row
        }
      }
      if (minimum_snps > 0) {
        new_row_min = calc_metrics(x, "Min", t, ref, minimum_snps, filter_missing)
        final_list_min[[length(final_list_min) + 1]] = new_row_min
      }
    }
    col_names = c("A1_Cutoff", "A2_Cutoff", "Total_SNPs", "N_noref", "SNPs_Tested", "N_Geno_Correct", "Genotype_Accuracy", "Heterozygosity")
  }
  if (length(final_list) > 0){
    final_table = do.call(rbind, final_list)
  } else {
    final_table = setNames(data.frame(matrix(ncol=length(col_names), nrow=0)), col_names)
  }
  if (length(final_list_min) > 0){
    final_table_min = do.call(rbind, final_list_min)
  } else {
    final_table_min = setNames(data.frame(matrix(ncol=length(col_names), nrow=0)), col_names)
  }
  sort_final_table = final_table %>%
    arrange(desc(.data$Genotype_Accuracy))
  sort_final_table_min = final_table_min %>%
    arrange(desc(.data$Genotype_Accuracy))
  return(list(sort_final_table, sort_final_table_min))
}
