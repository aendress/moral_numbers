# LLM responses

These files contain the responses of the large language models (LLMs). They are loaded by
`code/child_rmds/moral_numbers_LLMs.Rmd`, except where noted below. Each file can be opened in R with `load()`.

## Original simulations: `llm_test.all_exps.<model>.RData`

One file per cloud model, and one file for all local models (`local_models`).

- **Do not use the Experiment 3 data in these files** (`experimentID` `exp2b` and `exp2ac`). They were collected
  with a faulty prompt, and are removed by the analysis code when the files are loaded. Use the rerun below instead.
- The analyses use `gpt-5-mini.RData`, which combines the three `gpt-5-mini-reasoning-<level>.RData` files. The
  separate files are included for completeness.

## Rerun of Experiment 3: `llm_exp3_fixed_prompt.<model>[.<reasoning effort>].RData`

Responses to the corrected prompt.

- `metadata` lists the models, prompts and result files of the rerun.
- `claude-sonnet-5-5.refusal_replays` is used only by `code/child_rmds/moral_numbers_LLMs_exp3_claude_refusals.Rmd`.

## Human data

`moral_numbers_LLMs.Rmd` also loads `human_data_for_llm_analyses.RData`, which is not included here. It is created by
`code/moral_numbers.Rmd` when `SAVE_STUFF_FOR_LLM` is `TRUE`.
