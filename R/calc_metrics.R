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
#' @title Calculating metrics for a single set of allele 1 and allele 2 probability thresholds
#'
#' @param x Data frame of allele probabilities and genotype calls
#' @param A1_thresh Allele 1 probability threshold
#' @param A2_thresh Allele 2 probability threshold
#' @param ref Data frame of reference genotypes
#' @param minimum_snps Minimum number of SNPs required
#' @param filter_missing TRUE/FALSE to filter SNPs with missing allele 2 values
#'
#' @import data.table
#' @importFrom rlang .data
#'
#' @return return row of metrics for specified thresholds
#' @export
#'
calc_metrics = function(x, A1_thresh, A2_thresh, ref, minimum_snps, filter_missing) {
  . = NULL
  data.table::setDT(x)
  data.table::setDT(ref)
  if (!isTruthy(A2_thresh)) {
    if (A1_thresh == "Min") {
      x_sort = x[order(-GT_Prob)]
      if (nrow(x_sort) > minimum_snps) {
        x_sort = x_sort[1:minimum_snps]
      }
    } else {
      x_sort = x[GT_Prob >= as.numeric(A1_thresh)]
    }
    if (nrow(x_sort) == 0) return(NULL)

    x_sort[,geno := paste0(pmax(Allele1, Allele2), pmin(Allele1, Allele2))]
    x_sort[,het := as.integer(Allele1 != Allele2)]
    if (!"ref_geno" %in% names(ref)) {
      ref[,ref_geno := paste0(A1_order, A2_order)]
    }
  } else {
    if (filter_missing) {
      x = x[!(A2==99 & A2_Prob < A2_thresh)]
    }
    if (A1_thresh == "Min") {
      x_sort = x[A1 != 99][order(-A1_Prob)]
      if (nrow(x_sort) > minimum_snps) {
        x_sort = x_sort[1:minimum_snps]
      }
    } else {
      x_sort = x[A1_Prob >= as.numeric(A1_thresh)]
    }
    if (nrow(x_sort) == 0) return(NULL)

    x_sort[,A2_real := fcase(A2_Prob < A2_thresh | A2 == 99, A1, default = A2)]
    x_sort[,geno := paste0(pmax(A1, A2_real), pmin(A1, A2_real))]
    x_sort[,het := as.integer(A1 != A2_real)]
    if (!"ref_geno" %in% names(ref)) {
      ref[,ref_geno := paste0(A1_order, A2_order)]
    }
  }
  merged_ref = merge(x_sort, ref, by.x="Locus", by.y="Marker", all.x = T)
  n_snps_total=nrow(x_sort)
  n_noref = sum(is.na(merged_ref$ref_geno))
  n_snps_tested = n_snps_total - n_noref

  n_correct = sum(merged_ref$geno == merged_ref$ref_geno, na.rm=T)
  n_het = sum(x_sort$het, na.rm=T)
  if (!isTruthy(A2_thresh)) {
    snp_row = data.frame(A1_Cutoff=A1_thresh, A2_Cutoff=A2_thresh, Total_SNPs=n_snps_total, N_noref=n_noref, SNPs_Tested=n_snps_tested, N_Geno_Correct=n_correct, Genotype_Accuracy=n_correct/n_snps_tested, Heterozygosity = n_het/n_snps_total)
  } else {
    snp_row = data.frame(GT_Cutoff=A1_thresh, Total_SNPs=n_snps_total, N_noref=n_noref, SNPs_Tested=n_snps_tested, N_Geno_Correct=n_correct, Genotype_Accuracy=n_correct/n_snps_tested, Heterozygosity = n_het/n_snps_total)
  }
  return(snp_row)
  #}
}
