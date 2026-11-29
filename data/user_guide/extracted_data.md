<table class="table table-striped table-bordered">
<caption class="visually-hidden">Extracted Data Columns</caption>
<thead>
<tr>
<th scope="col">Column</th>
<th scope="col">Description</th>
<th scope="col">Type</th>
<th scope="col">Rules</th>
</tr>
</thead>
<tbody>
<tr><td>curve.id</td><td>Unique curve identifier; one id per curve</td><td>string</td><td>REQUIRED; Required for single-curve files (can use a single value like c1)</td></tr>
<tr><td>stressor.label</td><td>Name of the stressor for the entire file</td><td>string</td><td>REQUIRED; Must have exactly 1 unique non-NA value across the entire file</td></tr>
<tr><td>stressor.x</td><td>Numeric value of the stressor (x-axis)</td><td>numeric</td><td>REQUIRED; X-values only; Must be numeric</td></tr>
<tr><td>units.x</td><td>Units for stressor.x</td><td>string</td><td>REQUIRED; Must have exactly 1 unique non-NA value across the entire file</td></tr>
<tr><td>response.label</td><td>Name of the response variable (y-axis)</td><td>string</td><td>REQUIRED; Must have exactly 1 unique non-NA value across the entire file</td></tr>
<tr><td>response.y</td><td>Numeric value of the biological response (y-axis)</td><td>numeric</td><td>REQUIRED; Y-values only; Must be numeric</td></tr>
<tr><td>units.y</td><td>Units for response.y</td><td>string</td><td>REQUIRED; Must have exactly 1 unique non-NA value across the entire file</td></tr>
<tr><td>stressor.value</td><td>Optional curve-level descriptor (e.g., temperature 14, "low", replicate label)</td><td>any</td><td>OPTIONAL; Can be any type, preferably a string or number</td></tr>
<tr><td>lower.limit</td><td>Optional lower confidence/uncertainty bound for response.y</td><td>numeric</td><td>OPTIONAL; NA allowed</td></tr>
<tr><td>upper.limit</td><td>Optional upper confidence/uncertainty bound for response.y</td><td>numeric</td><td>OPTIONAL; NA allowed</td></tr>
<tr><td>sd</td><td>Optional standard deviation for response.y</td><td>numeric</td><td>OPTIONAL; NA allowed</td></tr>
<tr><td>plot.type</td><td>Visual format of the data (e.g., scatter plot, continuous curve, bar chart)</td><td>string</td><td>OPTIONAL; Must be 'scatter', 'curve', 'bar', or left blank</td></tr>
</tbody>
</table>

##### Examples of valid CSV files:
###### Valid CSV File with No Optional Columns and a Single Curve
```csv
curve.id,stressor.label,stressor.x,units.x,response.label,response.y,units.y
c1,temperature,0.5,degC,survival,92,percent
c1,temperature,1.0,degC,survival,85,percent
c1,temperature,1.5,degC,survival,70,percent
c1,temperature,2.0,degC,survival,66,percent

```
###### Valid CSV File with All Optional Columns and Multiple Curves
```csv
curve.id,stressor.label,stressor.x,units.x,response.label,response.y,units.y,stressor.value,lower.limit,upper.limit,sd
low_temp,water_temperature,5,degC,embryo_survival,0.95,proportion,5C,0.89,1.00,0.03
low_temp,water_temperature,10,degC,embryo_survival,0.92,proportion,5C,0.84,1.00,0.04
low_temp,water_temperature,15,degC,embryo_survival,0.88,proportion,5C,0.78,0.98,0.05
low_temp,water_temperature,20,degC,embryo_survival,0.86,proportion,5C,0.74,0.98,0.06
med_temp,water_temperature,5,degC,embryo_survival,0.85,proportion,10C,0.77,0.93,0.04
med_temp,water_temperature,10,degC,embryo_survival,0.75,proportion,10C,0.63,0.87,0.06
med_temp,water_temperature,15,degC,embryo_survival,0.60,proportion,10C,0.44,0.76,0.08
med_temp,water_temperature,20,degC,embryo_survival,0.55,proportion,10C,0.40,0.71,0.10
high_temp,water_temperature,5,degC,embryo_survival,0.70,proportion,15C,0.56,0.84,0.07
high_temp,water_temperature,10,degC,embryo_survival,0.50,proportion,15C,0.32,0.68,0.09
high_temp,water_temperature,15,degC,embryo_survival,0.30,proportion,15C,0.10,0.50,0.10
high_temp,water_temperature,20,degC,embryo_survival,0.10,proportion,15C,0.02,0.22,0.12

```
