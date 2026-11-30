What Libraries are necessary?

Renv::restore in the “Run_Scripts.R” file will give you all packages
<br>
<br>
Where does the data come from?


Eurostat data is downloaded via the scripts, no extra measures necessary
<br>
<br>
Almost all other necessary Data (EIA, OECD) is included in the package,
EXCEPT FOR FIGARO (TOO LARGE), you need to download them here:
https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/naio_10_fcp_ip1?format=TSV&compressed=true
https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/naio_10_fcp_ip2?format=TSV&compressed=true
https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/naio_10_fcp_ip3?format=TSV&compressed=true
https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/naio_10_fcp_ip4?format=TSV&compressed=true 
	4 zip files, put into „data/figaro raw“ and then extract
<br>
<br>

Other files (if necessary):
https://webfs-sti.oecd.org/files/STI-PIE/IOTs/2025/IOTs_TTL.zip (OECD)

https://www.eia.gov/dnav/pet/hist/LeafHandler.ashx?n=PET&s=RBRTE&f=A (Oil Prices)
