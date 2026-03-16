# Data Sources

## FDA GRAS Notification Inventory
- **Source**: FDA Center for Food Safety and Applied Nutrition (CFSAN)
- **URL**: https://www.cfsanappsexternal.fda.gov/scripts/fdcc/?set=GRASNotices
- **Format**: Excel (downloadable directly from FDA website)
- **Coverage**: All GRAS notifications since 1998 (1,100+ entries as of 2026)
- **Key fields**: GRN number, notifier, substance, date filed, FDA response date, FDA response type

## Firm-Level Outcomes
- **Source**: Crunchbase (via UChicago institutional access)
- **Key fields**: Founding date, funding rounds (dates, amounts), operating status, partnerships

## Patent Data (Robustness)
- **Source**: USPTO PatentsView (https://patentsview.org/)
- **Format**: Bulk download, free

## Note
Raw data files are not included in this repository due to licensing restrictions. 
The code in `01_download_clean_gras.R` documents the download and cleaning process.
