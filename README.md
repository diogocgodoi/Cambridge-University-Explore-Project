# Cambridge University Explore Project

| Folder | Contents |
| --- | --- |
| [01-foraging-task](01-foraging-task/) | JATOS study components, scripts, styles, images, environment data, and sounds |
| [02-power-analysis](02-power-analysis/) | Power analysis scripts, inputs, and outputs, with numbered univariate and multivariate subfolders |
| [03-quantity](03-quantity/) | Quantity analysis scripts, data, and cluster job launchers |
| [04-examples](04-examples/) | Standalone Python example |

## JATOS study

In JATOS, configure the task components in this order:

1. [Introduction](01-foraging-task/Intro_Experiment.html)
2. [Foraging game](01-foraging-task/game.html)
3. [Questionnaires](01-foraging-task/questionnaires.html)

Use the contents of `01-foraging-task/` as the study assets so the components
can resolve their relative paths. JATOS supplies `jatos.js`.

Some R and cluster scripts contain machine-specific working directories.
Review those paths before running the analyses from this checkout.
