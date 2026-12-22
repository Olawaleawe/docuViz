# docuViz

Turn any document into an interactive visual analysis with one command in R.

docuViz reads PDF, Word, PowerPoint, OpenDocument, EPUB, RTF, HTML, Markdown,
text, CSV and Excel files. It extracts the text, tables and structure, analyses
them, and produces charts, word clouds, networks, reports and a dashboard.

## Installation

```r
install.packages("docuViz")
```

Some features use optional packages. To install all of them:

```r
install.packages("docuViz", dependencies = TRUE)
```

The development version is on GitHub:

```r
# install.packages("remotes")
remotes::install_github("Olawaleawe/docuViz")
```

## One command

```r
library(docuViz)

# Try it with an example document
doc_auto(doc_example("article.docx"))

# Your own document, with results kept in a folder
doc_auto("my_document.pdf", output_dir = "results")
```

`doc_auto()` recognises the format, cleans the text, runs the analyses, draws
every suitable plot and writes a report that works in any browser.

## Step by step

```r
result <- doc_analyse("my_document.pdf")

summary(result)                            # key facts and sentences
doc_visualise(result)                      # every plot
doc_visualise(result, "network")           # one plot
doc_wordcloud(result, shape = "heart")
doc_report(result, "report.docx")          # or .html, .pdf, .pptx
doc_dashboard(result)
```

## What it covers

| Task | Functions |
|------|-----------|
| Read and extract | `doc_read()`, `doc_extract()`, `doc_formats()` |
| Clean text | `doc_clean()` |
| Profile and readability | `doc_profile()`, `doc_statistics()` |
| Words, phrases, context | `doc_frequency()`, `doc_ngrams()`, `doc_context()`, `doc_timeline()` |
| Keywords | `doc_keywords()` |
| Topics | `doc_topics()` |
| Sentiment | `doc_sentiment()`, `doc_lexicon()` |
| Word networks | `doc_network()` |
| Compare documents | `doc_compare()` |
| Tables and data | `doc_tables()` |
| Academic texts | `doc_summary()`, `doc_references()` |
| Questions and language models | `doc_ask()`, `doc_ai()` |
| Share results | `doc_report()`, `doc_dashboard()`, `doc_save_plots()` |
| Add your own methods | `doc_register()` |

Text analysis is supported in full for English, Portuguese, French, Spanish and
German. Other languages can be used without the built-in sentiment lexicon and
readability score.

## Privacy

Documents are analysed on your own computer. docuViz sends text to a language
model only if you pass one to `doc_ask()` or `doc_ai()`.

## Citation

Run `citation("docuViz")` in R.
