.cl_recipe <- function(...) {
  omop_recipe(variables = list(omop_variable('education', event = omop_event('observation', 1L),
    reducer = omop_reduce('last_value', value = 'value_as_concept_id'), labels = c('1' = 'variable'))), ...)
}

test_that('A27 appended maps survive native rendering and binding', {
  expect_identical(tail(names(formals(omop_variable)), 6L), c('broadcast','labels','column_names','date_spec','number_spec','category_spec'))
  expect_identical(tail(names(formals(omop_recipe)), 6L), c('publish','labels','column_names','date_spec','number_spec','category_spec'))
  r <- .cl_recipe(labels = c('2' = 'recipe', '1' = 'recipe'), column_names = c(education_1 = 'educated'))
  p <- recipe_to_plan(r)
  expect_identical(p$variables$education$labels, list('1' = 'variable'))
  expect_identical(p$options$labels, list('1' = 'recipe', '2' = 'recipe'))
  expect_error(recipe_to_plan(r, version = 1), 'labels/column_names')
  expect_true('output.concept_labels' %in% .plan_v2_operations(p))
  r2 <- .cl_recipe(labels = c('1' = 'recipe', '2' = 'recipe'), column_names = c(education_1 = 'educated'))
  expect_identical(.planNormalizedDigest(p)$sha256, .planNormalizedDigest(recipe_to_plan(r2))$sha256)
  r2$options$labels[['2']] <- 'different'
  expect_false(identical(.planNormalizedDigest(p)$sha256, .planNormalizedDigest(recipe_to_plan(r2))$sha256))
  expect_match(paste(recipe_explain(r, detail = "summary")$text, collapse = '\n'), 'merge')
  expect_error(recipe_to_plan(.cl_recipe(options = list(factor_concepts = FALSE))), 'always categories since 2.10.6')
  expect_error(recipe_to_plan(.cl_recipe(options = list(translate_concepts = FALSE, factor_concepts = FALSE))),
    'always categories since 2.10.6')
  ids <- .cl_recipe(options = list(translate_concepts = FALSE))
  expect_match(paste(recipe_explain(ids, detail = "summary")$text, collapse = '\n'), 'factors labelled by decimal concept ID')
})

test_that('A27 capability negotiation refuses maps on older servers', {
  p <- recipe_to_plan(.cl_recipe())
  ops <- .plan_v2_operations(p)
  session <- list(capabilities = list(a = list(recipe_language = list(version = 2L,
    operations = setdiff(ops, 'output.concept_labels')))))
  expect_error(.v2_assert_supported(p, session, 'a'), 'output.concept_labels')
})

test_that('A27 federation resolves names by ID and retains unused declarations', {
  rec <- function(id, name, version = '2026-01-01', origin = 'vocabulary', label = name) {
    list(id = id, name = name, version = version, vocabulary = 'SNOMED', origin = origin, label = label)
  }
  report <- function(rows) list(concept_protocol = 1L, levels = list(education = vapply(rows, function(r) r$id, '')),
    unsafe = character(), nfilter_levels_max = 40, concepts = list(education = rows), keys = c('person_id','education'), generated = list())
  sites <- list(a = report(list(rec('1','Old','2025-01-01'), rec('2','Same'), rec('4', NULL, origin = 'recipe', label = 'unused'))),
                b = report(list(rec('1','New'), rec('3','Same'), rec('4', NULL, origin = 'recipe', label = 'unused'))),
                c = report(list(rec('1',NULL), rec('2','Same'), rec('4', NULL, origin = 'recipe', label = 'unused'))))
  spec <- .conceptUnionReports(sites)
  expect_identical(spec$columns$education$levels, c('New','Same [2]','Same [3]','unused'))
  expect_identical(.conceptUnionReports(rev(sites)), spec)
  sites$c$unsafe <- 'education'
  sites$c$unsafe_rules <- list(education = 'nfilter.levels.max')
  expect_error(.conceptUnionReports(sites), "education.*site 'c'.*nfilter.levels.max.*Declare")
})

test_that('A27 merge prefixes stable keys while targets and concept recodes stay literal', {
  a <- omop_recipe(variables=list(omop_variable('age',table='person',column='year_of_birth')))
  b <- .cl_recipe(column_names=c(education_1='educated'),labels=c('2'='other'))
  combined <- recipe_merge(a,b,prefix='study')
  expect_identical(combined$options$column_names,c(study_education_1='educated'))
  expect_identical(combined$options$labels,c('2'='other'))
  expect_identical(combined$variables$study_education$labels,c('1'='variable'))
  expect_identical(recipe_to_plan(combined)$options$column_names,list(study_education_1='educated'))
})

test_that('A27 client checks final component names including numeric-only reports', {
  record <- function(id,name) list(id=id,name=name,vocabulary='v',version='1',origin='vocabulary',label=name)
  generated <- list(a_1=list(id='1',prefix='a_',suffix='',owner='a',explicit='same',candidates=list(record('1','One'))),
    b_2=list(id='2',prefix='b_',suffix='',owner='b',explicit='same',candidates=list(record('2','Two'))))
  report <- list(concept_protocol=1L,levels=list(),concepts=list(),unsafe=character(),nfilter_levels_max=40,
    keys=c('person_id','a_1','b_2'),generated=generated)
  expect_error(.conceptUnionReports(list(a=report,b=report)),'explicit name')
  report$generated$a_1$explicit <- 'education'
  expect_identical(unlist(.conceptUnionReports(list(a=report,b=report))$names),c(person_id='person_id',a_1='education',b_2='same'))
})

test_that('A27 explain uses only a matching successful-publication receipt', {
  p <- recipe_to_plan(.cl_recipe())
  session <- list(concept_presentation=list(key=.conceptPlanKey(p),sites=c('a','b'),
    components=list('output/output'='education: 1 -> New; vocabulary conflict: New / Old; version 2026-01-01; newest comparable version; bytewise name tie')))
  lines <- .conceptPublishedExplain(session,p,list(a=NULL,b=NULL))
  expect_match(paste(lines,collapse='\n'),'vocabulary conflict: New / Old')
  expect_match(paste(lines,collapse='\n'),'version 2026-01-01')
  expect_length(.conceptPublishedExplain(session,p,list(a=NULL)),0)
  p$options$translate_concepts <- FALSE
  expect_length(.conceptPublishedExplain(session,p,list(a=NULL,b=NULL)),0)
  expect_length(.conceptPublishedExplain(list(),p,list(a=NULL,b=NULL)),0)
})

 test_that('A27 public label constructors reject Unicode whitespace only', {
  for (label in c('\f','\v','\u00a0','\u2003','\u0085')) {
    expect_error(omop_variable('cause', table='death', column='cause_concept_id',
      labels=setNames(label,'45000123')), 'nonempty UTF-8')
    expect_error(omop_recipe(labels=setNames(label,'45000123')), 'nonempty UTF-8')
  }
})


test_that("tagged reports do not cap the shared union after site admission", {
  report <- function(ids) list(concept_protocol = 1L,
    levels = list(cause = ids), unsafe = character(), nfilter_levels_max = 2,
    concepts = list(cause = lapply(ids, function(id) list(id = id, origin = "fallback"))),
    keys = c("person_id", "cause"), generated = list())
  spec <- .conceptUnionReports(list(a = report(c("2", "10")), b = report(c("10", "30"))))
  expect_identical(spec$columns$cause$levels, c("2", "10", "30"))
})
