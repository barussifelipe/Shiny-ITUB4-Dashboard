Financial Dashboard Project
===========================

1\. Purpose of the Project
--------------------------

The primary purpose of this project is to build an interactive financial dashboard that visualizes key performance indicators (KPIs) and financial statements for a company. It allows users to filter financial data by year and quarter to instantly analyze metrics such as total assets, liabilities, net income, margins, and the Income Statement (DRE - Demonstração do Resultado do Exercício). The project is designed to be highly adaptable, serving as a template that can be deployed independently for various clients or companies.

2\. Project Structure
---------------------

The project is organized into specific directories and files to separate the data, application logic, and deployment configurations:

*   **dashboard.R**: The core application file containing both the UI and Server logic. It is responsible for rendering the dashboard interface and fetching/processing the necessary information from the data folder (and database connections).
    
*   **data/**: This directory is structured to hold the specific datasets and financial records required to populate the dashboard.
    
*   **deploy/**: This folder contains the necessary configurations for Docker deployment. It was specifically built to enable seamless and isolated deployments for each client, effectively simulating an environment where two or more different companies are managed independently.
    

3\. Content of dashboard.R
--------------------------

The dashboard.R script is a complete R Shiny application utilizing libraries such as shinydashboard, DBI, dplyr, ggplot2, and DT.

Key components of the file include:

*   **Database Connection:** Establishes a connection to a local PostgreSQL database (financial) to query the core data (data1 and data2).
    
*   **UI (User Interface):** \* A sidebar menu navigating between a Managerial Overview ("Resumo") and the Income Statement ("DRE").
    
    *   Interactive filter controls (Checkbox group buttons) for selecting specific Years (2023, 2024) and Quarters (1T, 2T, 3T, 4T).
        
    *   A grid of valueBox widgets displaying critical financial metrics: Cash Variation, Total Assets, Total Liabilities, Net Worth, Gross/Net Revenue, Operational Expenses, EBIT, Net Income, Margins, and ROE.
        
*   **Server Logic:** \* Reactive functions to filter the dataset based on the user's selected timeframe.
    
    *   Mathematical calculations for derived KPIs (e.g., EBIT Margin, Net Margin, and ROE).
        
    *   Visualizations using ggplot2, including a bar chart for Net Income per quarter, a comparative chart for Revenue vs. EBIT vs. Net Income, and an area chart showing the DRE evolution.
        
    *   An interactive data table (using the DT package) displaying the financial numbers with conditional formatting (green for positive, red for negative).
        
<img width="1280" height="686" alt="image" src="https://github.com/user-attachments/assets/a7c5b934-1231-4d99-ba94-6ce3210e4f4e" /><br>
<em>1. Indicators and metrics of the analyzed company</em>

<img width="1280" height="687" alt="image" src="https://github.com/user-attachments/assets/d30aa857-ce6e-4142-bb77-bf9e62d42280" /><br>
<em>2. Net Profit, Net Revenue and EBIT per quarter and their visualizations.</em>

<img width="1280" height="691" alt="image" src="https://github.com/user-attachments/assets/f83f97e5-216a-4d55-a861-3f4311f0c95b" /><br>
<em>3. P&L Statement in a CSV dynamic table</em> 

<img width="1280" height="373" alt="image" src="https://github.com/user-attachments/assets/1785a9bb-7d72-4ad5-8b65-c8cd839ad432" /><br>
<em>4. P&L Statement with Net Profit, Net Revenue and EBIT evolution per quarter.</em>




4\. Further Work
----------------

While the dashboard achieves its core functionality, future iterations of this project will focus on the following improvements:

*   **Better Data Fetching:** Since the main purpose of this iteration was to successfully build and deploy the dashboard interface itself, the data extraction layer can be heavily optimized. Future work will include building more robust and efficient database queries and streamlining how the app reads from the data folder.
    
*   **Enhanced Dashboard Formatting:** We aim to improve the visual aesthetics, layout responsiveness, and overall user experience of the UI. This includes refining chart tooltips, standardizing color schemes, and making the data tables easier to read on smaller screens.
