# -*- coding: utf-8 -*-
"""
Spyder 编辑器 - 30万抽样 & 全面分析 & 空间制图版 (含 P值检验)
功能：
1. 读取 & 筛选：基于 kNDVI_significant_degradation_clip.tif (1=显著退化)
2. 抽样：退化点和非退化点各 300,000 个
3. 建模：XGBoost
4. 归因：Step 7 (全局)
5. 制图：Step 8 -> 识别所有退化点的主导驱动因子并输出 TIF
   * 修改：Step 4 偏依赖图标题增加 Spearman 相关系数和 P值
"""

import os
import numpy as np
import pandas as pd
import rasterio
import xgboost as xgb
import shap
import matplotlib.pyplot as plt
from pygam import LinearGAM, s
from matplotlib import font_manager
from matplotlib.backends.backend_pdf import PdfPages
from sklearn.model_selection import train_test_split
from scipy.stats import spearmanr  # [新增] 用于计算P值

# 配置 matplotlib 字体 (Windows)
plt.rcParams['font.sans-serif'] = ['SimHei']
plt.rcParams['axes.unicode_minus'] = False

# ==============================================================================
#  主程序
# ==============================================================================
if __name__ == '__main__':

    # --- 1. 环境与文件设置 ---
    work_dir = r"D:/37_Phd_thesis/0_Chapter2/3.5_clip/"
    if not os.path.exists(work_dir):
        print(f"路径不存在: {work_dir}")
        exit()
    os.chdir(work_dir)
    print(f"工作路径: {os.getcwd()}")

    # 文件列表
    file_dict = {
        "kNDVI_sen": "kNDVI_sen.tif",  # Y
        "Sig_Mask": "kNDVI_significant_degradation_clip.tif",  # 筛选器

        # --- 原有驱动因子 (X) ---
        "Cropland_expansion": "Cropland_expansion.tif",
        "dem": "dem_mountain.tif",
        "flood": "floodside_mountain_01.tif",
        "graze": "Graze_sen1.tif",
        "mine": "Mine_mountain.tif",
        "Pop_sen": "Pop_sen.tif",
        "pre_mean": "pre_mean_1km_mountain.tif",
        "pre_sen": "pre_sen_clip.tif",
        "slope": "slope_mountain.tif",
        "tem_sen": "tem_sen_clip.tif",
        "temp_mean": "temp_mean_1km_mountain.tif",
        "Urban_expansion": "Urban_expansion.tif"
    }

    # ==========================================================================
    #  Step 1 & 2: 读取数据 -> 30万抽样 -> 构建训练集
    # ==========================================================================
    print("\n[Step 1 & 2] 读取数据并抽样 (目标各30万)...")

    # 读取 Y 和 Mask
    with rasterio.open(file_dict["kNDVI_sen"]) as src:
        # 保存 metadata 用于最后输出 TIF
        meta_profile = src.profile
        img_height = src.height
        img_width = src.width
        y_arr = src.read(1).flatten().astype('float32')
        if src.nodata is not None: y_arr[y_arr == src.nodata] = np.nan

    if not os.path.exists(file_dict["Sig_Mask"]): raise FileNotFoundError("Mask missing")
    with rasterio.open(file_dict["Sig_Mask"]) as src:
        sig_arr = src.read(1).flatten().astype('float32')
        if src.nodata is not None: sig_arr[sig_arr == src.nodata] = np.nan

    # LULC 掩膜
    valid_lulc_mask = np.ones(len(y_arr), dtype=bool)
    if os.path.exists("2001_lucc.tif"):
        with rasterio.open("2001_lucc.tif") as src:
            lulc_arr = src.read(1).flatten()
            valid_lulc_mask = ~np.isin(lulc_arr, [5, 6, 7])

    # 确定索引
    basic_valid = (~np.isnan(y_arr)) & (~np.isnan(sig_arr)) & valid_lulc_mask

    # 【重要】idx_deg 包含了整个地图上所有满足条件的显著退化点索引
    idx_deg = np.where(basic_valid & (sig_arr == 1))[0]
    idx_non = np.where(basic_valid & (y_arr >= 0))[0]

    print(f"原始样本库 -> 显著退化: {len(idx_deg)}, 非退化: {len(idx_non)}")
    if len(idx_deg) == 0: raise ValueError("无显著退化点")

    # --- 抽样 300,000 (用于训练模型) ---
    TARGET_NUM = 300000
    rng = np.random.default_rng(42)

    sample_deg = rng.choice(idx_deg, size=TARGET_NUM, replace=False) if len(idx_deg) > TARGET_NUM else idx_deg
    sample_non = rng.choice(idx_non, size=TARGET_NUM, replace=False) if len(idx_non) > TARGET_NUM else idx_non

    final_cell_ids = np.concatenate([sample_deg, sample_non])
    rng.shuffle(final_cell_ids)

    # 提取训练数据
    data_dict = {'kNDVI_sen': y_arr[final_cell_ids], 'is_significant': sig_arr[final_cell_ids]}
    for name, filename in file_dict.items():
        if name in ["kNDVI_sen", "Sig_Mask"]: continue
        if os.path.exists(filename):
            with rasterio.open(filename) as src:
                arr = src.read(1).flatten().astype('float32')
                if src.nodata is not None: arr[arr == src.nodata] = np.nan
                data_dict[name] = arr[final_cell_ids]

    df_model = pd.DataFrame(data_dict).dropna()
    print(f"清洗NA后原始行数: {len(df_model)}")

    # 准备训练数据
    y = df_model['kNDVI_sen']
    X = df_model.drop(columns=['kNDVI_sen', 'is_significant'])
    feature_names = X.columns.tolist()

    # ==========================================================================
    #  Step 3: 模型训练
    # ==========================================================================
    print("\n[Step 3] 训练 XGBoost...")
    X_train, X_val, y_train, y_val = train_test_split(X, y, test_size=0.2, random_state=42)

    model = xgb.XGBRegressor(
        objective='reg:squarederror', n_estimators=2000, learning_rate=0.05,
        max_depth=8, subsample=0.8, colsample_bytree=0.8, n_jobs=-1, random_state=42
    )
    model.fit(X_train, y_train, eval_set=[(X_train, y_train), (X_val, y_val)], verbose=100)

    # ==========================================================================
    #  Step 4: 结果绘图
    # ==========================================================================
    print("\n[Step 4] 生成分析图表...")

    # 计算变量重要性以确定 Top 变量
    imp_df = pd.DataFrame({'Feature': feature_names, 'Gain': model.feature_importances_})
    imp_df = imp_df.sort_values(by='Gain', ascending=False)
    imp_df.to_csv("1_Variable_Importance.csv", index=False)

    plt.figure(figsize=(10, 6))
    plt.barh(imp_df['Feature'][:15][::-1], imp_df['Gain'][:15][::-1])
    plt.title("Variable Importance (Gain)")
    plt.tight_layout()
    plt.savefig("1_Variable_Importance.pdf")
    plt.close()

    # 初始化 Explainer
    explainer = shap.TreeExplainer(model)

    # 全局 SHAP Summary

    print("绘制全局 SHAP Summary...")

    sample_size_plot = min(100000, len(X))
    X_global_sample = X.sample(sample_size_plot, random_state=999)
    shap_values_global = explainer.shap_values(X_global_sample)

    # --------------------------------------------
    # ✅ 反转的 Viridis: 黄色 → 蓝紫  (viridis_r)
    # --------------------------------------------
    custom_cmap = plt.cm.get_cmap('viridis_r')

    plt.figure()
    plt.title(f"SHAP Summary: Global Sample (N = {sample_size_plot})")

    shap.summary_plot(
        shap_values_global,
        X_global_sample,
        show=False,
        cmap=custom_cmap,  # 使用反向 viridis
        color_bar=True
    )

    plt.savefig("2_SHAP_Summary_Global.svg", bbox_inches='tight', format='svg')
    plt.close()

    import matplotlib.pyplot as plt
    from scipy.stats import spearmanr
    import numpy as np

    print("绘制全局偏依赖图 (Top 12, 含 GAM P值)...")

    top_vars = imp_df['Feature'].head(12).tolist()

    # 不画拟合线的变量
    no_fit_vars = ["mine", "flood", "Urban_expansion", "Cropland_expansion"]

    # 不进行 3σ 过滤的变量
    no_filter_vars = ["mine", "flood", "Urban_expansion", "Cropland_expansion"]

    # 全局字体设置
    plt.rcParams['font.size'] = 24
    plt.rcParams['font.family'] = 'Arial'

    for var in top_vars:
        if var not in X_global_sample.columns:
            continue

        x_raw = X_global_sample[var].values
        y_raw = shap_values_global[:, X_global_sample.columns.get_loc(var)]

        # ========== 异常值处理 ==========
        if var in no_filter_vars:
            x_plot, y_plot = x_raw, y_raw
        else:
            mean_x, std_x = np.mean(x_raw), np.std(x_raw)
            mean_y, std_y = np.mean(y_raw), np.std(y_raw)
            mask_final = (
                    (x_raw >= mean_x - 3 * std_x) & (x_raw <= mean_x + 3 * std_x) &
                    (y_raw >= mean_y - 3 * std_y) & (y_raw <= mean_y + 3 * std_y)
            )
            x_plot, y_plot = x_raw[mask_final], y_raw[mask_final]

        if len(x_plot) < 10:
            continue

        # ========== 绘图初始化 ==========
        fig, ax = plt.subplots(figsize=(8, 6))

        # 散点
        ax.scatter(x_plot, y_plot, alpha=0.2, s=20, color='#1f77b4')

        # ========== GAM 拟合与 P 值计算 ==========
        # 只有不在排除列表里的变量才进行 GAM 拟合
        if var not in no_fit_vars:
            try:
                # 1. 定义并拟合 GAM 模型
                # n_splines=10 是控制平滑度的参数，可以根据数据量调整，默认通常够用
                gam = LinearGAM(s(0, n_splines=10)).fit(x_plot, y_plot)

                # 2. 获取 P 值
                # pygam 的 summary() 是打印输出，我们需要直接访问统计量
                # gam.statistics_['p_values'] 返回一个数组，因为这里只有一个 s(0)，所以取第一个
                p_val = gam.statistics_['p_values'][0]

                p_str = "p < 0.001" if p_val < 0.001 else f"p = {p_val:.3f}"

                # 3. 生成拟合曲线数据
                x_grid = np.linspace(x_plot.min(), x_plot.max(), 100)
                y_gam = gam.predict(x_grid)

                # 4. 绘制黑色拟合线
                ax.plot(x_grid, y_gam, color='black', linewidth=3)

                # 5. 在图上标注 P 值 (位置选在左上角或右上角，根据数据分布调整)
                # 这里默认放在左上角
                ax.text(0.05, 0.95, p_str, transform=ax.transAxes,
                        fontsize=24, verticalalignment='top', fontfamily="Arial")

            except Exception as e:
                print(f"GAM fit failed for {var}: {e}")

        # ========== 格式美化 ==========
        ax.set_xlabel(var, fontsize=24, fontfamily="Arial", fontweight='bold')
        ax.set_ylabel("SHAP Value", fontsize=24, fontfamily="Arial", fontweight='bold')
        ax.tick_params(labelsize=24)
        font = font_manager.FontProperties(family='Arial', size=24)
        for label in ax.get_xticklabels() + ax.get_yticklabels():
            label.set_fontproperties(font)

        # ========== 保存 ==========
        fig.savefig(f"4_SHAP_Dependence_{var}.png", dpi=300, bbox_inches='tight')  # dpi 改为 300 够用了，1000太慢
        plt.close()
    # ==========================================================================
    #  Step 7: 全局样本定量归因
    # ==========================================================================
    print("\n[Step 7] 计算【全局样本】详细因子贡献表...")
    shap_all = explainer.shap_values(X)
    results_global = pd.DataFrame({
        'Variable': feature_names,
        'Mean_SHAP': np.mean(shap_all, axis=0),
        'Mean_Abs_SHAP': np.mean(np.abs(shap_all), axis=0)
    })
    results_global['Contribution_Type'] = results_global['Mean_SHAP'].apply(
        lambda x: "Aggravate" if x < 0 else "Alleviate" if x > 0 else "Neutral"
    )
    results_global['Importance_Percent'] = (results_global['Mean_Abs_SHAP'] / results_global[
        'Mean_Abs_SHAP'].sum()) * 100
    results_global.to_csv("7_Global_Contributors_Quantified.csv", index=False)

    # ==========================================================================
    #  Step 8: [新增] 提取所有显著退化点 -> 识别主导驱动因子 -> 生成 TIF
    # ==========================================================================
    print("\n[Step 8] 开始进行空间制图：识别所有显著退化点的主导驱动因子...")

    # 1. 提取所有退化点的特征数据
    # 注意：idx_deg 是在 Step 1 中获取的所有显著退化点的索引（未抽样）
    print(f"正在提取 {len(idx_deg)} 个显著退化点的特征数据，请稍候...")

    deg_data_dict = {}
    for name, filename in file_dict.items():
        if name in ["kNDVI_sen", "Sig_Mask"]: continue  # 跳过非X变量
        # 重新读取文件提取特定像素值，避免内存溢出
        with rasterio.open(filename) as src:
            # 读取全部并展平
            arr_full = src.read(1).flatten().astype('float32')
            if src.nodata is not None: arr_full[arr_full == src.nodata] = np.nan
            # 只提取显著退化点的数据
            deg_data_dict[name] = arr_full[idx_deg]

    # 构建 DataFrame (保持与训练时列顺序一致)
    df_deg_all = pd.DataFrame(deg_data_dict)

    # 确保列顺序与训练用的 X 一致
    df_deg_all = df_deg_all[feature_names]

    # 处理可能的 NaN (虽然 Step 1 已经筛选过，但为了保险)
    # 这里我们只标记有效行，方便后面映射回索引
    valid_rows_mask = df_deg_all.notna().all(axis=1)
    df_deg_valid = df_deg_all[valid_rows_mask]

    # 对应的原始索引也需要筛选
    idx_deg_final = idx_deg[valid_rows_mask]

    print(f"有效退化点数量: {len(df_deg_valid)}")

    if len(df_deg_valid) > 0:
        # 2. 计算这些点的 SHAP 值
        print("正在计算空间 SHAP 值 (可能需要几分钟)...")
        # 这是一个耗时操作，如果点非常多 (>100万)，建议分批处理，但通常几十万点可以直接跑
        shap_values_deg = explainer.shap_values(df_deg_valid)

        # 3. 识别主导驱动因子 (绝对值最大的 SHAP 值对应的列索引)
        # axis=1 表示在每一行(每个像素)中找最大值
        dominant_driver_ids = np.argmax(np.abs(shap_values_deg), axis=1)

        # 4. 生成 TIF 映射
        print("正在生成 GeoTIFF...")

        # 创建一个全为 -1 (nodata) 的空白数组，大小与原图一致
        out_raster = np.full(img_height * img_width, -1, dtype='int16')

        # 将计算出的驱动因子 ID 填入对应的空间位置
        out_raster[idx_deg_final] = dominant_driver_ids

        # 重塑为 2D 矩阵
        out_raster = out_raster.reshape((img_height, img_width))

        # 保存 TIF
        output_tif_path = "8_Dominant_Driver_Spatial.tif"

        # 更新 metadata
        meta_profile.update(
            dtype=rasterio.int16,
            count=1,
            nodata=-1,
            compress='lzw'
        )

        with rasterio.open(output_tif_path, 'w', **meta_profile) as dst:
            dst.write(out_raster, 1)

        print(f"主导因子空间分布图已保存: {output_tif_path}")

        # 5. 保存图例 (ID -> 变量名)
        legend_df = pd.DataFrame({
            'ID': range(len(feature_names)),
            'Variable': feature_names
        })
        legend_df.to_csv("8_Dominant_Driver_Legend.csv", index=False)
        print("图例已保存: 8_Dominant_Driver_Legend.csv")

    else:
        print("警告: 有效退化点数据为空，跳过制图。")

    print("\n=== 全部任务完成 ===")