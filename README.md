# One-Rule Threshold Classifier
**R · Interpretable classification · Traffic data**

Train a one-feature threshold rule over speed, lane changes, and brightness, then apply a generated classifier to the held-out traffic file.

## Use the checked-in classifier

From the repository root with R installed:

```bash
Rscript HW_03_Chang_Ethan_Classifier.r Data_33.csv
```

Pass the **filename only**: the script prepends `TEST_SUITE_33/`. It prints the number of aggressive and non-aggressive predictions.

The committed rule uses **LANE_CHANGES > 2** for the aggressive class.

## Re-run training

```bash
Rscript HW_03_Chang_Ethan.r
```

The training script reads the supplied files under `HW_03_Data/` and generates a classifier. Running training can overwrite `HW_03_Chang_Ethan_Classifier.r`; preserve it separately if you want to compare the checked-in rule with a new run.

[Training source](HW_03_Chang_Ethan.r) · [Classifier](HW_03_Chang_Ethan_Classifier.r) · [Course report](HW_03_Chang_Ethan.pdf)

## Scope and assumptions

The inputs must contain the expected `SPEED`, `LANE_CHANGES`, and `BRIGHTNESS` columns. The classifier reports prediction counts, not accuracy; accuracy requires comparison against labels. The rule is specific to this course dataset and is not a validated real-world driver classifier.

Original assignment data, training logic, and generated rule are preserved.
