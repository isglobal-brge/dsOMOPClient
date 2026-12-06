<div id="main" class="col-md-9" role="main">

# Worked study patterns

<div class="ref-description section level2">

Start with `recipe_study_change()` for baseline/follow-up comparisons.
The installed library supplies the other study building blocks:

-   Cohort comparison:

    `cohort.active_comparator`: new users of two declared treatments,
    baseline variables and survival on the same roster.

-   Adherence:

    `drug.adherence_components`: private covered-days and observation
    denominators. Their ratio needs the study's denominator rule.

-   Survival:

    `survival.first_event`, `survival.competing_risk`, and
    `survival.recurrent_events`: declare outcomes and risk windows.

-   Longitudinal:

    `panel.measurements`, `panel.incidence`, `panel.sccs`,
    `longitudinal.event_log`: period or event rows; these tables do not
    themselves fit a longitudinal model.

-   Derived variables:

    `comorbidity.*` and typed `omop_formula_*` constructors: fixed
    clinical definitions with declared units and inputs.

Discover exact inputs with `recipe_library_describe(id)`, bind with
`recipe_bind()`, inspect with `recipe_explain()` and publish with
`recipe_execute()`. A table that passes publication still needs the
chosen analysis endpoint's disclosure checks. The accompanying
`study-patterns` vignette contains complete client declarations.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_study_change`, `recipe_library_list`, `recipe_study_bundle`

</div>

</div>

</div>
