# Cambridge University Explore Project

Study 2 uses an online foraging game to investigate how people balance exploration, reward learning and energy conservation, and how these decisions relate to depression, anxiety and intolerance of uncertainty.

| Folder | Contents |
| --- | --- |
| [01-foraging-task](01-foraging-task/README.md) | Browser study components, scripts, styles, images, environment data, and sounds |
| [02-power-analysis](02-power-analysis/README.md) | Power analysis scripts, inputs, and outputs, with numbered univariate and multivariate subfolders |
| [03-quantity](03-quantity/README.md) | Quantity analysis scripts, data, and cluster job launchers |

## Run the study locally

In VS Code, open `01-foraging-task/Intro_Experiment.html` with Live Server.
You can also serve `01-foraging-task/` from any static web server and open
`Intro_Experiment.html` over HTTP or HTTPS. The introduction leads to the game
and then the questionnaires. To use a participant ID, append
`?PROLIFIC_PID=YOUR_ID` to the starting URL.

Results are stored in the current browser tab and are available as individual CSV
downloads on the completion screen. Download them before closing the tab.

Some R and cluster scripts contain machine-specific working directories.
Review those paths before running the analyses from this checkout.
