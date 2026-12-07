# Measure Callback

This
[mlr3misc::Callback](https://mlr3misc.mlr-org.com/reference/Callback.html)
scores the hyperparameter configurations on additional measures while
tuning. Usually, the configurations can be scored on additional measures
after tuning (see
[ArchiveBatchTuning](https://mlr3tuning.mlr-org.com/dev/reference/ArchiveBatchTuning.md)).
However, if the memory is not sufficient to store the
[mlr3::BenchmarkResult](https://mlr3.mlr-org.com/reference/BenchmarkResult.html),
it is necessary to score the additional measures while tuning. The
measures are not taken into account by the tuner.

The callback can also score the configurations on the train sets of the
resampling, e.g. to compare train and test performance. For this, the
learner must predict on the train sets
(`predict_sets = c("train", "test")`), and the additional measure must
be scored on them (`predict_sets = "train"`).

## Examples

``` r
clbk("mlr3tuning.measures")
#> <CallbackBatchTuning:mlr3tuning.measures>: Additional Measures Callback
#> * Active Stages: on_eval_before_archive, on_optimization_begin

# additionally score the configurations on the accuracy measure
instance = tune(
  tuner = tnr("random_search", batch_size = 2),
  task = tsk("sonar"),
  learner = lrn("classif.rpart", cp = to_tune(1e-04, 1e-1, logscale = TRUE)),
  resampling = rsmp("cv", folds = 3),
  measures = msr("classif.ce"),
  term_evals = 4,
  callbacks = clbk("mlr3tuning.measures", measures = msr("classif.acc"))
)

# additionally score the configurations on the train sets
instance = tune(
  tuner = tnr("random_search", batch_size = 2),
  task = tsk("sonar"),
  learner = lrn("classif.rpart",
    cp = to_tune(1e-04, 1e-1),
    predict_sets = c("train", "test")
  ),
  resampling = rsmp("cv", folds = 3),
  measures = msr("classif.ce"),
  term_evals = 4,
  callbacks = clbk("mlr3tuning.measures",
    measures = msr("classif.ce", predict_sets = "train", id = "ce_train")
  )
)

as.data.table(instance$archive)[, .(cp, classif.ce, ce_train)]
#>            cp classif.ce  ce_train
#>         <num>      <num>     <num>
#> 1: 0.07932199  0.3267771 0.1706461
#> 2: 0.08204467  0.3267771 0.1706461
#> 3: 0.06370113  0.3171153 0.1490634
#> 4: 0.07845559  0.3267771 0.1706461
```
