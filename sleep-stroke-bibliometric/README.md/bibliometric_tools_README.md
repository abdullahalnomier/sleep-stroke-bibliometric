
# README for Bibliometric Analysis Tools (CiteSpace, R Studio, VOSviewer, Scimago Graphica)

This document provides comprehensive instructions for using the following bibliometric analysis tools:
- **CiteSpace** (for co-citation and cluster analysis)
- **R Studio** (for statistical analysis and data visualization)
- **VOSviewer** (for network visualizations)
- **Scimago Graphica** (for geographic and temporal visualizations)

These tools are widely recognized for their capacity to analyze bibliometric data, map research trends, and visualize networks of scientific collaborations and topics. This README is designed to guide researchers in effectively utilizing these tools with bibliometric data to explore scholarly patterns, identify emerging trends, and understand the relationships between publications, authors, institutions, and keywords.

## 1. Data Overview

The data utilized for this analysis pertains to **perioperative stroke** and **sleep disorders**, obtained from major bibliographic databases including **Scopus**, **Web of Science Core Collection (WoSCC)**, and **PubMed**. The dataset includes bibliographic records containing essential metadata such as:
- **Author names**,
- **Publication titles**,
- **Keywords**,
- **Journal names**,
- **Citations**,
- **Publication years**,
- **Abstracts**.

This dataset allows for in-depth analysis of research trends in the intersection of sleep disorders and perioperative stroke. It is formatted in either **CSV** or **TXT** format, which is commonly exported from these databases for bibliometric analysis.

### Example of Data Columns:
- **Title**: The title of each publication.
- **Authors**: The list of authors for each article.
- **Keywords**: A set of keywords assigned to the article.
- **Source**: The journal or conference where the article was published.
- **Year**: Year of publication.
- **Citations**: Number of citations the publication has received.

## 2. Using the Tools: Data Upload and Analysis

Below are the instructions for uploading and analyzing bibliometric data in **CiteSpace**, **R Studio**, **VOSviewer**, and **Scimago Graphica**.

### 2.1 **CiteSpace**: Visualization and Analysis of Co-citation Networks
CiteSpace is a Java-based software tool designed to analyze and visualize patterns and trends in scientific literature. It is especially useful for co-citation and cluster analysis, allowing researchers to identify key research themes and influential authors.

#### Installation:
1. Download **CiteSpace** from the official website: [CiteSpace Download](http://cluster.cis.drexel.edu/~cchen/citespace/).
2. Follow the installation instructions for your operating system.

#### Uploading Data:
1. Open **CiteSpace**.
2. Load your dataset by going to **File > Open** and selecting the data file (e.g., in `.txt` or `.csv` format).
3. Choose the type of analysis you wish to perform (e.g., co-citation, keyword co-occurrence).
4. Adjust time slices, thresholds, and other parameters based on your research objectives.
5. Generate and visualize the analysis (e.g., networks of co-citations or co-authorships).

#### Example Workflow:
- **Co-citation Analysis**: Load data from Scopus, select co-citation analysis, and adjust time slices to explore how research topics evolve over time.

### 2.2 **R Studio**: Statistical Analysis and Visualization
R Studio is a comprehensive Integrated Development Environment (IDE) for the R programming language, which is ideal for performing statistical analyses and visualizing bibliometric data.

#### Installation:
1. Download and install **R** from [R Project](https://www.r-project.org/).
2. Install **R Studio** from [R Studio Download](https://posit.co/download/rstudio-desktop/).

#### Uploading Data:
1. Open **R Studio** and load your data using the `read.csv()` function:
   ```R
   data <- read.csv("path_to_your_file/sleep_perioperative_data.csv")
   ```

#### Analyzing Data:
1. Install the **bibliometrix** package:
   ```R
   install.packages("bibliometrix")
   library(bibliometrix)
   ```
2. Perform bibliometric analysis using `biblioAnalysis()` function:
   ```R
   results <- biblioAnalysis(data)
   plot(results)
   ```

#### Key Functions:
- **biblioAnalysis()**: General bibliometric analysis function.
- **biblioshiny()**: Interactive interface for visualizing bibliometric data.

### 2.3 **VOSviewer**: Visualization of Bibliometric Networks
**VOSviewer** is a tool used to visualize bibliometric networks, including co-authorship, co-citation, and keyword co-occurrence networks.

#### Installation:
1. Download **VOSviewer** from [VOSviewer Official Site](https://www.vosviewer.com/).
2. Install and run the software.

#### Uploading Data:
1. Open **VOSviewer**.
2. Import bibliometric data (e.g., from Scopus, WoS) in **.csv** or **.txt** format.
3. Choose the analysis type: co-authorship, co-citation, or keyword co-occurrence.
4. Adjust parameters such as the threshold for minimum occurrences and visualize the resulting network.

#### Example Workflow:
- **Co-authorship Network**: Import data from Scopus, run co-authorship analysis, and generate a network visualization.

### 2.4 **Scimago Graphica**: Geographic and Temporal Visualization of Research Output
**Scimago Graphica** is a tool used to visualize scientific publications across geographic locations and time periods, providing insights into the global distribution of research.

#### Installation:
1. Register for access at [Scimago Graphica](https://www.scimagojr.com/).
2. Download and install the software.

#### Uploading Data:
1. Open **Scimago Graphica**.
2. Import bibliometric data (e.g., from Scopus or WoS).
3. Customize the visualizations by selecting the desired time periods and countries.

#### Example Workflow:
- **Geographic Visualization**: Visualize the distribution of publications by country and track trends over time.

## 3. Further Instructions for Use

- **CiteSpace**: Focuses on citation analysis and keyword clustering. Users can perform co-citation analysis, examine clusters of influential research, and visualize knowledge fields over time.
- **R Studio**: Offers the flexibility to conduct custom analyses using a wide array of statistical techniques and libraries. It is ideal for large datasets, enabling researchers to manipulate and visualize complex bibliometric data.
- **VOSviewer**: Best for creating network visualizations that display relationships between authors, keywords, or articles. It is useful for visualizing collaboration patterns in academic research.
- **Scimago Graphica**: Perfect for exploring geographic and temporal patterns, such as the distribution of research activities across countries or over time.

## 4. Conclusion

This README provides detailed instructions on how to prepare, upload, and analyze bibliometric data using **CiteSpace**, **R Studio**, **VOSviewer**, and **Scimago Graphica**. These tools will help researchers identify key research themes, publication trends, and collaboration networks, facilitating a deeper understanding of scientific literature and guiding future research directions.

By following these steps, you will be able to make full use of each tool's capabilities, leading to more insightful and impactful bibliometric analyses.

