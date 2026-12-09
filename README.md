# FLC3treePlot
FLC3treePlot

check it why keywords uploaded file for name labels being trasformed to be upper capitation(大寫) instead of original 小寫

上午7:39
The keyword upload readers were converting every keyword to uppercase with toupper(). I removed that conversion in both the network and LDA paths, so labels now preserve the capitalization in the uploaded CSV (app.R (line 702), LDA path (line 746)).

I verified both code paths were changed. I couldn’t run the app here because Rscript is not installed in this environment.

上午7:39
write readme.md for github for the FLCA3TreePlots in app.R

上午10:10
Created README.md for FLCA3TreePlots. It covers setup, input formats, a sample keyword CSV, the LDA/TAAA workflow, plots, downloads, and the app’s simplified FLCA implementation.

I checked the instructions against app.R. I couldn’t run the app because Rscript is unavailable here.


已編輯 README.md
查看變更
上午10:11



README.md
# FLCA3TreePlots

An R Shiny app for exploring weighted networks with a simplified strongest-link FLCA graph, comparing its clusters with other community detection methods, and viewing the results as trees and other plots. It also has a separate workflow that compares LDA and FLCA topics from rows of keyword phrases and assigns articles to topics with TAAA.

The runnable app is [`app.R`](app.R). It includes its own plotting code; the other R files in this folder are not sourced when the app starts.

## Run locally

Install [R](https://cran.r-project.org/) and these packages:

```r
install.packages(c("shiny", "DT", "igraph", "dplyr", "tibble", "readr", "circlize"))
```

For the optional **Run LDA/TAAA** workflow, also install:

```r
install.packages(c("tm", "topicmodels", "slam"))
```

From the project directory, run:

```r
shiny::runApp(".")
```

You can also open `app.R` in RStudio and select **Run App**.

## Use the app

The app starts with editable demo nodes and edges. Select an input mode in the sidebar, adjust the settings, and click **Run analysis** to refresh the network results. The **Data** tab shows the nodes and edges used in that run. Uploads are limited to 50 MB.

| Upload option | Expected data | How it is used |
| --- | --- | --- |
| Keyword rows or station pairs | A CSV with one record per row and one complete keyword phrase per cell; or an `A1,A2[,WCD]` / `Leader,follower[,WCD]` pair file | Keyword rows produce co-occurrence links: WCD counts records shared by each pair. Pair files retain their supplied links; missing WCD defaults to 1. |
| Name + numeric observations (Lin's CCC) | First column contains unique names; at least two subsequent numeric observation columns | Node values are row means. Pairwise Lin's concordance correlation coefficient (CCC) supplies link weights. A `Profile` column is ignored. |
| Separate nodes and edges | Required edges CSV with `Leader,follower,WCD`; optional nodes CSV with `name,value,value2,carac` | The app cleans the network and generates nodes from edges when no nodes file is supplied. |

CSV files should have a header row. For example, a keyword-row CSV can look like this:

```csv
Keyword1,Keyword2,Keyword3
climate change,public health,heat
public health,heat,urban planning
climate change,heat,urban planning
```

For keyword or station-pair uploads, the app accepts UTF-8 and CP950/Big5 text. It can also read a `TaipeiMRT.R` file containing a quoted `coword_text` pair list without executing the R file. Keyword labels retain the capitalization supplied in the CSV. If the selected top keywords have no co-occurring pair, increase the keyword limit or use a file with shared records.

For the CCC option, the app includes a downloadable `10meterwomen.csv` sample. It also recognizes the `Gene,logFC,log10P` layout and lets you select a `log10P` group.

### Compare LDA, FLCA, and TAAA on keyword rows

After uploading a keyword-row CSV, click **Run LDA/TAAA**. This action is separate from **Run analysis** and opens the **LDA + TAAA** tab. Each nonempty row is treated as one article, and each cell as one keyword phrase. The file needs at least three nonempty article rows and three distinct keywords. Station-pair files cannot be used for this workflow.

LDA compares topic counts from 2 through 6, limited by the data, using three fits per count. It selects the count with the highest mean UMass coherence. FLCA groups phrases using co-occurrence links and a strongest-link rule, without a preset topic count. TAAA then assigns each article to a topic using votes from its phrases, with phrase frequency resolving ties. The tab shows coherence tables, phrase and article assignments, and downloadable PNG trees with up to 23 nodes each.

## Results

The network analysis includes a full network, weighted heatmap, centrality and bridge views, the reduced FLCA graph, dendrogram, horizontal and vertical tree plots, chord and Sankey diagrams, SSplot, and Kano plot. The **Tree plot** tab offers a vector PDF and 300 dpi PNG. Tables and CSV downloads are available for cleaned nodes and edges, centrality, community memberships, quality measures, and ranking.

The **FLCA Rules** tab describes the reference rules, but the app currently computes a simplified max-link FLCA graph. Its displayed clusters do not enforce every rule in `flca_ms_sil_module.R`. Community method results can be skipped or fail on some inputs; their status appears in the quality table. In particular, the optimal community search is skipped above 25 nodes or 100 edges to keep the app responsive.
