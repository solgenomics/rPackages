rcbd <- function(scale=1, effect=0.6) {
  d <- expand.grid(germplasmName=paste0('CP-', 1:8), blockNumber=factor(1:4), stringsAsFactors=TRUE)
  d$trait <- (10 + as.numeric(d$germplasmName) * effect + c(0, 1.5, -1, 2)[d$blockNumber] +
              0.8 * sin(seq_len(nrow(d)))) * scale
  d
}

fit <- function(d) lmerTest::lmer(trait ~ germplasmName + (1|blockNumber), data=d)

test_that("the ANOVA table shows a p value below 0.001 as <0.001, not 0", {
  m <- fit(rcbd())
  p <- stats::anova(m)[['Pr(>F)']]
  expect_lt(p, 1e-4)

  for (tableType in c('text', 'html')) {
    table <- paste(getAnovaTable(m, tableType=tableType, traitName='trait'), collapse='\n')
    expect_match(table, '< ?0\\.001')
    expect_no_match(table, 'e-0', fixed=TRUE)
    expect_no_match(table, '0.0000', fixed=TRUE)
  }
})

test_that("the ANOVA table keeps 3 significant digits of a p value from 0.001", {
  m <- fit(rcbd(effect=0.3))
  p <- stats::anova(m)[['Pr(>F)']]
  expect_gt(p, 0.001)
  expect_lt(p, 0.01)

  for (tableType in c('text', 'html')) {
    table <- paste(getAnovaTable(m, tableType=tableType, traitName='trait'), collapse='\n')
    expect_match(table, as.character(signif(p, 3)), fixed=TRUE)
    expect_no_match(table, '< ?0\\.001')
  }
})

test_that("a trait with small values keeps them in the ANOVA table", {
  m <- fit(rcbd(scale=1/1000))
  a <- stats::anova(m)

  extensions <- c(text='.txt', html='.html')
  for (tableType in names(extensions)) {
    path <- tempfile(fileext=extensions[[tableType]])
    table <- tryCatch({
      getAnovaTable(m, tableType=tableType, out=path)
      paste(readLines(path), collapse='\n')
    }, finally=unlink(path))

    expect_match(table, format(a[['Sum Sq']], digits=4), fixed=TRUE)
    expect_match(table, format(a[['Mean Sq']], digits=4), fixed=TRUE)
  }
})

exactMeans <- function(m) as.data.frame(summary(lsmeans::lsmeans(m, 'germplasmName')))$lsmean

test_that("close adjusted means stay distinct in the numeric result", {
  d <- rcbd(scale=1/1000)
  target <- c('CP-1'=0.012345671, 'CP-2'=0.012345674)
  for (entry in names(target)) {
    plots <- d$germplasmName == entry
    d$trait[plots] <- d$trait[plots] - mean(d$trait[plots]) + target[[entry]]
  }
  m <- fit(d)
  exact <- exactMeans(m)
  means <- getAdjMeans(modelOut=m, traitName='trait')

  expect_equal(signif(exact[1], 6), signif(exact[2], 6))
  expect_lt(means[[2]][1], means[[2]][2])
  expect_identical(means[[2]], exact)
})

test_that("large adjusted means also keep their full numeric precision", {
  m <- fit(rcbd(scale=1000))
  means <- structureAdjMeans(m, 'trait')

  expect_true(all(exactMeans(m) >= 1e4))
  expect_identical(means[[2]], exactMeans(m))
})

fitRandom <- function(d) lmerTest::lmer(trait ~ (1|germplasmName) + (1|blockNumber), data=d)

exactBlups <- function(m) {
  lme4::ranef(m)$germplasmName[['(Intercept)']] + lme4::fixef(m)[['(Intercept)']]
}

test_that("random effects adjusted means keep their full numeric precision", {
  for (scale in c(1/1000, 1, 1000)) {
    m <- fitRandom(rcbd(scale=scale))
    means <- structureAdjMeans(m, 'trait', genotypeEffectType='random')

    expect_named(means, c('germplasmName', 'trait_Adjusted_means_random_effects'))
    expect_identical(means$germplasmName, rownames(lme4::ranef(m)$germplasmName))
    expect_identical(means[[2]], exactBlups(m))
  }
})

test_that("small random effects adjusted means are not rounded to 5 decimals", {
  m <- fitRandom(rcbd(scale=1/1000))
  means <- getAdjMeans(modelOut=m, traitName='trait', genotypeEffectType='random')

  expect_true(any(means[[2]] != round(means[[2]], 5)))
  expect_identical(means[[2]], exactBlups(m))
})
