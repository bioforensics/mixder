
<!-- README.md is generated from README.Rmd. Please edit that file -->

# MixDeR - Current Version: 1.0

<!-- badges: start -->

<!-- badges: end -->

MixDeR (**Mix**ture **De**convolution in **R**) is a workflow (with a
Shiny app) for performing mixture deconvolution of genotypes developed
from either the ForenSeq Kintelligence assay or a custom SNP panel.
MixDeR performs the deconvolution of two-contributor mixtures using
[EuroForMix](https://github.com/oyvble/euroformix/) or
[EFMmps](https://github.com/oyvble/EFMmps), ultimately developing single
source GEDmatch PRO/FamilyTreeDNA reports of the individual contributor
genotypes.

This method requires extensive validation of the settings. MixDeR
provides the option of calculating various metrics for evaluating the
accuracy of the deduced SNP genotypes. This is extremely useful when
determining settings, specifically the allele 1 probability threshold,
the allele 2 probability threshold, and the minimum number of SNPs.

*Note: MixDeR (and EFM/EFMmps) assume the mixture samples are composed
of two contributors. MixDeR is able to identify and alert the user to
samples that may be potentially either single source or consist of a
mixture with a large mixture ratio (i.e. \> 1:100 ratio between
contributors). In these scenarios, the user is warned to be cautious
with the minor contributor inferred genotyping results.*

MixDeR version 0.8 and later provides the option to perform ancestry
prediction using principal component analysis (PCA). Additional
information can be found in the **Ancestry Prediction** section.

The MixDeR paper can be cited with the following:

    Mitchell, R., Peck, M., Gorden, E., & Just, R. (2025). MixDeR: A SNP mixture 
    deconvolution workflow for forensic genetic genealogy. Forensic Science 
    International: Genetics, 76, 103224, doi: 10.1016/j.fsigen.2025.103224

## Usage

To launch the shiny app:

    library(mixder)
    mixder()

To use the command line, please see the R API page in the MixDeR
documentation.

Please see [MixDeR documentation](bioforensics.github.io/mixder/) for
further information.
