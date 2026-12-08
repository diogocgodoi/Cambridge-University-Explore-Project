# Online foraging task

Study 2 adapts the lab foraging task for online use. It tests how people balance exploration and energy conservation, and whether depression, anxiety and intolerance of uncertainty are associated with how they respond to rewards and uncertainty. The study protocol also predicts that participants will use distinct foraging strategies.

## What participants do

1. Read the study information, consent, provide demographic information and review the instructions.
2. Complete 18 trials in six blocks of three. In each trial, participants can use the arrow keys to search a landscape for hidden energy points or rest to recover a predictable amount. Each step costs one point. The current game asks participants to rate mood and energy, estimate the energy available in the next environment and rate their confidence. The protocol also specifies an anxiety rating.
3. Complete questionnaires covering depression, anxiety, pleasure, rumination and intolerance of uncertainty. At the end, the browser offers CSV downloads.

Blocks vary in season (summer or winter), reward level (high or low) and the landmark type favoured by the hidden reward rule (tree, water or crag). Each rule applies for two consecutive blocks. The order is counterbalanced, including whether summer or winter is paired with high rewards. Participants learn the reward patterns through experience.

## Implementation and exports

- `Intro_Experiment.html` and `intro.js` handle the introduction, consent, demographics and instructions.
- `game.html` and `game-environment.js` handle trial order, map loading, movement, points, resting, ratings and game logs.
- `questionnaires.html` and `questionnaires.js` handle questionnaire responses and the completion screen. `study.js` manages participant IDs and CSVs in browser session storage.
- [Images and maps](img/) supply the visual and spatial data. [Sounds](sounds/) contains audio assets.

Serve this folder over HTTP and open `Intro_Experiment.html`. Append `?PROLIFIC_PID=YOUR_ID` to supply a participant ID. The current browser build stores demographics, questionnaire responses, trial summaries, block logs and the randomisation schedule in the tab session. Download the CSVs before closing the tab. See the [quantity analysis](../03-quantity/) for the expected analysis inputs.
