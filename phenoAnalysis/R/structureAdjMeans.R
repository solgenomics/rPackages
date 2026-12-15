#' calculates the genotype adjusted means for a trait.
#'
#'calculates the genotype adjusted means for a trait.
#' @param modelOut a lmer model output.
#' @param traitName a character vector or string of the trait name of interest in the dataset.
#' @param adjMeansVariable name of the variable adjusted means to calculate for, the default is germplasmName.
#' @return a dataframe of the adjusted means for the genotypes. Fixed effects means and
#'   random effects BLUPs are returned at the full numeric precision of the model estimates.
#' @export
#'

structureAdjMeans <- function(modelOut,
                              traitName=NULL,
                              genotypeEffectType='fixed',
                              adjMeansVariable='germplasmName') {

  if (genotypeEffectType == 'fixed') {
    genolsmean     <- lsmeans(modelOut, adjMeansVariable)
    genolsmeanSumm <- summary(genolsmean)
    genoMeans      <- genolsmeanSumm[c(adjMeansVariable, 'lsmean')]

    names(genoMeans)[2] <- paste0(traitName, '_Adjusted_means_fixed_effects')

    return(genoMeans)
  } else {

    blups <- lme4::ranef(modelOut)
    blups <- blups[[adjMeansVariable]]
    names(blups) <- traitName

    # The intercept is added as a number, not pasted into a formula, which
    # would keep only 15 significant digits of it.
    blups[[traitName]] <- blups[[traitName]] + lme4::fixef(modelOut)[['(Intercept)']]
    adjMeans <- rownames_to_column(blups, adjMeansVariable)
    names(adjMeans)[2] <- paste0(traitName, '_Adjusted_means_random_effects')

     return(adjMeans)
  }

}
