import numpy as np
import matplotlib.pyplot as plt
from scipy.stats import gaussian_kde

import matplotlib
# Set the font to Times New Roman, size 10
matplotlib.rcParams['font.family'] = 'Times New Roman'
matplotlib.rcParams['font.size'] = 17
matplotlib.rcParams['font.sans-serif'] = ['Times New Roman']
# Raw data
data = {
    "scenario": ["All", "Multi", "Single","Family", "Social", "Work"],
    "k": [],
    "R":[],
    "prop_80": [],
    "k_ci": [],
    "R_ci":[]
}

k_values = np.array(data["k"])
cz_values = np.array(data["R"])
prop_values = np.array(data["prop_80"])
scenarios = data["scenario"]

# 1. Kernel density estimation (directly based on `prop_80`)
# Create grid
cz_grid = np.linspace()
k_grid = np.linspace()
cz_mesh, k_mesh = np.meshgrid(cz_grid, k_grid)

# Stack the data into 2D coordinates
positions = np.vstack([cz_mesh.ravel(), k_mesh.ravel()])
values = np.vstack([cz_values, k_values])


kde = gaussian_kde(values, weights=prop_values)  # Use prop_80 as weights
density = kde(np.vstack([cz_mesh.ravel(), k_mesh.ravel()])).reshape(cz_mesh.shape)

# 3. Scale density to the range of prop_80
density_min, density_max = density.min(), density.max()
density = (density - density_min) / (density_max - density_min) * max(prop_values)

from matplotlib.colors import LinearSegmentedColormap

colors = [
    # First version
    "#FEF2F2",
    "#FDD9DB",
    "#FAD2D3",
    "#F5AFAF",
    "#DA514E"
]
cmap = LinearSegmentedColormap.from_list("custom_cmap", colors)

# 2. Plot heatmap
plt.figure(figsize=(8, 6))
contour = plt.contourf(cz_mesh, k_mesh, density, levels=25, cmap=cmap)
cbar = plt.colorbar(contour)

# Define a list of colors for each scenario's confidence interval
scenario_colors = [
     "#606060",
    "#427AB2",
    "#9B59B6",
    "#69AA80",
    "#EEC085",
    "#DD5F5D"
]

# 4. Add different colored scatter points and annotations
for i, scenario in enumerate(data["scenario"]):
    k_err = np.array([k_values[i] - data["k_ci"][i][0], data["k_ci"][i][1] - k_values[i]])
    cz_err = np.array([cz_values[i] - data["R_ci"][i][0], data["R_ci"][i][1] - cz_values[i]])
    plt.errorbar(cz_values[i], k_values[i], xerr=[[cz_err[0]], [cz_err[1]]], yerr=[[k_err[0]], [k_err[1]]],
                 fmt='o', color=scenario_colors[i], label=scenario if i == 0 else "", capsize=5)

# 4. Add legend and title
# plt.title("Heatmap of Transmission Heterogeneity", fontsize=14)
# plt.xlabel("Mean secondary cases", fontsize=12)
# plt.ylabel("Dispersion parameter (k)", fontsize=12)
# plt.legend(title="Category", loc="upper right")
plt.tight_layout()
# Set tick style
plt.xticks(ticks=np.arange(), fontsize=17)
plt.yticks(ticks=np.arange(), fontsize=17)
# Save and display
output_path = ''
plt.savefig(output_path, dpi=300)
print(f"Image saved to {output_path}")
plt.show()