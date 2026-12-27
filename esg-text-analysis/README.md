# How do companies write about ESG?

A text analysis of the 2025 sustainability reports of 18 companies (automotive and cosmetics / personal care; EU, USA, China), done in R.

**Author:** Viktoriia | viktoriabornyakova02@gmail.com |

## Motivation

I am interested in how standardised corporate documents are: how much of a report is template, and which patterns recur. ESG reports are a convenient test case. They share a lot of standard language, so similarities and differences are relatively easy to spot, and the topic is current.

I chose two contrasting industries: automotive, an industrial and heavily regulated sector with a large environmental footprint, and cosmetics and personal care, a consumer-facing sector that often uses "natural" and "bio" messaging. The three regions (EU, USA, China) let me look for traces of different regulation, culture and history in how reports are written.

## Expectations before the analysis

- **EU:** mostly regulatory vocabulary with many references to standards; heavy to read.
- **USA:** a more polished narrative, but still centred on business, profit and economics.
- **China:** strongly structured, though less than the EU.

## Data

| | EU | USA | China |
|---|---|---|---|
| **Auto** | Mercedes-Benz, Renault, Stellantis | GM, Rivian, Tesla | Geely, NIO, SAIC |
| **Cosmetics** | Beiersdorf, Henkel, Puig | Coty, Colgate-Palmolive, Kenvue | Chicmax, Shanghai Jahwa, Yatsen |

"Cosmetics" in the figures stands for cosmetics and personal care: Henkel, Colgate-Palmolive and Kenvue also make products that are not cosmetics. For Beiersdorf, Mercedes-Benz, Puig and Renault I used only the sustainability section of the annual report (page ranges are in [`page_ranges.csv`](page_ranges.csv)); the other reports are standalone ESG reports. The reports themselves are not included (copyright) and can be downloaded from the companies' websites.

## Methods

I analysed the reports in four ways: a dictionary of six ESG categories, clustering of similar reports, a topic model, and the most frequent word pairs and triples. All code is in `esg_analysis.R`.

## Results

### ESG categories

![Categories by company](categories_by_company.png)

![Categories by region](categories_by_region.png)

Chinese reports put the most weight on social topics (about 34% of dictionary hits). Their share of environmental vocabulary is about 17%, clearly lower than in the EU and US reports (28-31%). Governance (about 11%) and innovation vocabulary (about 15%) are somewhat higher than in the other regions. With the full dictionary, environmental vocabulary led in the EU reports, but this lead disappeared once very general words such as "sustainability" were removed, so I do not treat it as a finding.

### Which reports are similar?

![Dendrogram](clusters_dendrogram.png)

The dendrogram shows four groups: Chinese cars (Geely, NIO, SAIC), US cars (Tesla, GM, Rivian), Chinese cosmetics (Jahwa, Chicmax, Yatsen) and one large group of Western reports (all EU reports plus Coty, Colgate and Kenvue). With a coarser cut into three clusters, Chinese and US cars share one branch. In the robustness check the US cars stayed together under every setting and the Western group under three of four settings. The Chinese cars sometimes moved towards the Chinese cosmetics when company names and format words were removed, so that group is the least stable.

### Themes

![Topic shares](topics_heatmap.png)

The topic "product quality and users" is strongest in the Chinese reports: Jahwa, Yatsen and SAIC (about 50%) and Chicmax (about 40%). The topic of electric vehicles and batteries dominates the reports of the US automakers Tesla, Rivian and GM (48-55%). The biodiversity and taxonomy topic is prominent in most European reports but almost absent at Henkel (3%); it appears to reflect the ESRS reporting format rather than the industry. Brand narrative is most characteristic of Henkel (62%), Kenvue (40%), Colgate (30%) and Coty (26%). Topic names are my own interpretation.

### Typical phrases

![Trigrams](trigrams.png)

Chinese reports are characterised by the language of management systems (quality, safety and information security management systems; supply chain management). EU reports rely more on regulatory vocabulary (double materiality assessment, climate change mitigation, business conduct policies). US reports talk about targets, transition plans and recycled materials (science based targets, climate transition plan, post consumer recycled). Some phrases depend on individual reports: in the US auto and Chinese cosmetics groups, "climate related risks" comes mainly from GM and Chicmax.

### Compared with my expectations

The expectation for the EU fits: the European reports lean on regulatory language and on the ESRS format. The Chinese reports do show a strong management-system language, but I did not measure how structured the documents are, so I cannot compare this with the EU. I could not test the expectation for the US (a business-focused narrative) with these methods: what stood out in the US reports were targets, programmes and electric vehicles.

## Challenges

- ESG reporting has its own dense vocabulary and many standard phrases, so differences between reports are subtle and clear patterns are hard to separate from shared terminology.
- Preparing the data took several filtering steps, and the dictionaries had to be checked more than once.
- The reports differ a lot in structure and length (from a few thousand to well over 100,000 words). Part of this comes from the report type (sections of annual reports vs. standalone ESG reports), which makes comparison difficult and firm conclusions risky.

## Limitations

- Only 18 reports and no statistical tests, so the results describe this sample.
- The documents differ in type (annual-report sections vs. standalone ESG reports; GM's report covers climate disclosures only), and the English versions of the Chinese reports may be translations.
- Topic names are my own interpretation.

## What I would do next

Enlarge the sample and check whether the patterns hold, or whether less obvious factors, such as report type, explain the differences between regions. I would also try other industries, including very similar ones rather than only contrasting ones.

## Running the code

Install the packages listed at the top of `esg_analysis.R`, put the PDFs in `pdf/` and `page_ranges.csv` in `data/`, and run the script from top to bottom.

*I used an AI assistant (Claude) for debugging and code review. The research questions, interpretation and conclusions are mine.*
