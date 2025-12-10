import pandas as pd
import numpy as np
import seaborn as sns
import matplotlib.pyplot as plt

matrix_df = pd.read_excel("", index_col=0)

matrix_df = matrix_df.iloc[::-1]

plt.rcParams['font.family'] = 'Times New Roman'
plt.rcParams['font.size'] = 20
plt.rcParams['font.sans-serif'] = ['Times New Roman']
# 创建热力图
plt.figure(figsize=(8, 10))
sns.set(font_scale=1.2)  # 设置字体大小

from matplotlib.colors import LinearSegmentedColormap
colors = [
    "#E4EDF5",
    "#DD5F5D"
]

cmap = LinearSegmentedColormap.from_list("custom_cmap", colors)

# 绘制热力图
heatmap = sns.heatmap(matrix_df, fmt=".2f",cmap=cmap, square=True,annot_kws={"color": "black"},annot=True)

# 设置注释的字体大小为20，并调整颜色
for text in heatmap.texts:
    # 获取文本值
    text_value = float(text.get_text())
    # 如果值大于等于15，则设置文本颜色为白色，否则保持黑色
    if text_value >= 15:
        text.set_color("black")
    else:
        text.set_color("black")
    # 设置字体大小
    text.set_size(18)
# 添加网格线
heatmap.grid(True, which='both', linestyle='--', linewidth=0.5)

# # 调整颜色条位置
cbar = heatmap.collections[0].colorbar
# cbar.set_ticks([0, 0.5])
# cbar.set_ticklabels(['0', '0.5'])
heatmap.get_xaxis().set_visible(False)  # 隐藏 x 轴
heatmap.get_yaxis().set_visible(False)  # 隐藏 y 轴
# 保存热力图
plt.tight_layout()
plt.savefig("", dpi=300, bbox_inches='tight')
