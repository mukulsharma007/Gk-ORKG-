# Python version: 3.4
# Requirements: pandas==2.2.0, matplotlib==3.8.2

import statistics
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.gridspec as gridspec

data = pd.read_csv(r"C:\Users\sharm\AppData\Local\Programs\Python\Python39\gkatzelis-2021-1\gkatzelis-2021-1\9gv4jslq.csv", sep=";")

result = {"(20, 40]": [], "(40, 60]": [], "(60, 80]": [], "(80, 100]": []}

for index, row in data.iterrows():
    if row["methods"] != "Direct Comparison to a reference period" and row["methods"] != "Direct Comparison to a Reference Period: Meteorology discussed, not quantified":
        continue
    if pd.isna(row["NO2_prcnt_change"]):
        continue
    si = float(row["StringencyIndex"])
    median_decrease_pno2 = float(row["NO2_prcnt_change"])

    if si >= 20 and si < 40:
        result["(20, 40]"].append(median_decrease_pno2)
    elif si >= 40 and si < 60:
        result["(40, 60]"].append(median_decrease_pno2)
    elif si >= 60 and si < 80:
        result["(60, 80]"].append(median_decrease_pno2)
    elif si >= 80 and si < 100:
        result["(80, 100]"].append(median_decrease_pno2)
    else:
        print("Out of range: {}, {}, {}".format(index, si, median_decrease_pno2))

print("PNO2 decreased between {} and {}".format(statistics.median(result["(40, 60]"]), statistics.median(result["(80, 100]"])))

fig = plt.figure(1, layout="constrained")
fig.set_figwidth(5)

plt.title("PNO2")
plt.boxplot(result.values())
plt.xticks([1, 2, 3, 4], ["20-40", "40-60", "60-80", "80-100"])
plt.xlabel("Stringency index")
plt.ylabel("Percentage change (account for meteorology)")
plt.show()
#save the figure
fig.savefig('pno2_decrease_by_stringency_index.png', bbox_inches='tight', dpi=300)
print("Saved figure as pno2_decrease_by_stringency_index.png")
#print total number of studies
print(f"Total number of studies: {len(data)}")