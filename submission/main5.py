import pandas as pd
import numpy as np
import matplotlib.pyplot as plt

# Load the data
data = pd.read_csv(r'C:\Users\sharm\AppData\Local\Programs\Python\Python39\gkatzelis-2021-1\gkatzelis-2021-1\9gv4jslq.csv', sep=';')

# Use only direct comparison studies


# Remove missing
data = data.dropna(subset=['NO2_prcnt_change', 'StringencyIndex', 'Country', 'FirstAuthor', 'GeographicalRegion'])

# Which continents do you have?
continents = ['Europe', 'Asia', 'Africa', 'America','Oceania']

for continent in continents:
    subset = data[data['GeographicalRegion'].str.contains(continent, case=False, na=False)]
    if subset.empty:
        print(f"No data for {continent}")
        continue
    
    # Group by country and calculate stats
    stats = subset.groupby('Country').agg(
        median_no2=('NO2_prcnt_change', 'median'),
        p25_no2=('NO2_prcnt_change', lambda x: np.percentile(x, 25)),
        p75_no2=('NO2_prcnt_change', lambda x: np.percentile(x, 75)),
        median_si=('StringencyIndex', 'median'),
        n_pubs=('FirstAuthor', 'nunique'),
        n_datasets=('NO2_prcnt_change', 'count')
    ).reset_index()

    

    fig, ax = plt.subplots(figsize=(10, 6))
    sc = ax.scatter(
        stats['Country'],
        stats['median_no2'],
        c=stats['median_si'],
        s=120,
        cmap='viridis',
        edgecolor='k',
        zorder=3
    )
    ax.errorbar(
        stats['Country'],
        stats['median_no2'],
        yerr=[stats['median_no2'] - stats['p25_no2'], stats['p75_no2'] - stats['median_no2']],
        fmt='none', ecolor='gray', alpha=0.7, capsize=5, zorder=2
    )
    for i, row in stats.iterrows():
        ax.annotate(
            f"({row['n_pubs']}, {row['n_datasets']})",
            (i, row['median_no2']),
            textcoords="offset points", xytext=(0,10), ha='center', fontsize=8, color='black'
        )
    cbar = plt.colorbar(sc, ax=ax, label='Median Stringency Index')
    ax.set_ylabel('Observed NO$_2$ Median Decrease (%)')
    ax.set_xlabel('Country')
    ax.set_title(f'Observed Median NO$_2$ Decrease by Country in {continent}\n'
                 '(Error bars: 25th–75th percentiles; Numbers: (#pubs, #datasets))')
    ax.set_xticks(range(len(stats['Country'])))
    ax.set_xticklabels(stats['Country'], rotation=45, ha='right')
    plt.tight_layout()
    plt.show()
    #save the figure
    fig.savefig(f'no2_decrease_by_country_{continent}.png', bbox_inches='tight', dpi=300)
    print(f"Saved figure for {continent} as no2_decrease_by_country_{continent}.png")
    #pie chart measurement platforms used by china, india, others countries
    measurement_platforms = subset['platform'].value_counts()
    #by three countries india china and others
    measurement_platforms = measurement_platforms[measurement_platforms.index.isin(['China', 'India']) | ~measurement_platforms.index.isin(['China', 'India'])]
    measurement_platforms = measurement_platforms.rename(index=lambda x: 'Others' if x not in ['China', 'India'] else x)
    #plot pie chart
    if measurement_platforms.empty:
        print(f"No measurement platforms data for {continent}")
        continue
    print(f"Measurement platforms used in {continent}:\n{measurement_platforms}")
    # Plot pie chart
    plt.figure(figsize=(8, 8))
    plt.pie(measurement_platforms, labels=measurement_platforms.index, autopct='%1.1f%%', startangle=140, colors=plt.cm.tab20c.colors)
    plt.title(f'Measurement Platforms Used in {continent}')
    plt.axis('equal')  # Equal aspect ratio ensures that pie chart is circular.
    plt.show()
