# Spain's electricity, updated daily

Feeds the page **Energy > Is Today Normal?** on https://deanodoesdata.net

| Piece | Where | Job |
|---|---|---|
| Script | `pipeline/update_electricity.R` | Collect, check and store the data |
| Timer | `.github/workflows/update-electricity.yml` | Runs the script every morning on GitHub |
| Data | `energy/electricity-today/electricity_daily.csv` | One row per day since 1 January 2023, in MWh |
| Page | `energy/electricity-today/index.qmd` | Reads the newest CSV from GitHub and draws the dashboard |

The timer only updates the CSV. The page reads that file by itself, so the site
does **not** need publishing again each day.

## Everyday rule

**Pull before you start work.** The robot saves a new commit most mornings, so your
PC is usually one step behind.

## Checks

The script looks for days where:

- a day appears twice
- the technologies don't add up to the total (more than 0.5% out)
- a day's total is outside 200,000 to 1,300,000 MWh

If a recent day (last 14 days) or more than 20 days fail, nothing is saved. One or two
odd days further back are left out and listed in the log. The script also stops if
there has been no new data for more than 5 days.

Missing days are listed in the log and tried again on the next run.

## If the robot fails

Open the **Actions** tab on GitHub, click the run with the red cross, then the red step.

| Message | What to do |
|---|---|
| `Red Electrica did not answer` | Usually temporary. Click **Re-run jobs** later. If it happens every day, their site may be blocking GitHub: run the script on your PC and push instead. |
| `Checks failed, nothing was saved` | Read the reason in the log. The page is safe and still shows the last good data. |
| `Permission denied` or `403` when saving | Settings > Actions > General > Workflow permissions > **Read and write permissions** > Save. |
| `cannot open file 'pipeline/update_electricity.R'` | The script isn't on GitHub yet. Commit and push it. |

GitHub pauses timers after 60 days with no activity in the repository. If that
happens, open the workflow in the Actions tab and click **Enable workflow**.

Data: Red Electrica, REData API (https://www.ree.es/en/apidatos).
