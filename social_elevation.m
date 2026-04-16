clear;
clc;

% === 1. 读取栅格数据 ===
[dem, R_dem]   = readgeoraster('D:/37_Phd_thesis/0_Chapter2/3.5.3/LAI_income_groups/L_Dem_Ecological_Social.tif');
[pa,  R_pa]    = readgeoraster('D:/37_Phd_thesis/0_Chapter2/3.5.3/LAI_income_groups/L_Ecological_0_Social_1.tif');  % 保护区: >1, 非保护区: 0
[area_raster, R_area] = readgeoraster('D:/37_Phd_thesis/0_Chapter2/3.5.3/LAI_income_groups/L_Area_Ecological_Social.tif'); % 每个像元面积 (km²)

% === 2. 去除无效数据 ===
valid_mask = ~isnan(dem) & ~isnan(pa) & ~isnan(area_raster) & ...
             dem > -1000 & area_raster > 0;
dem_valid  = dem(valid_mask);
pa_valid   = pa(valid_mask);
area_valid = area_raster(valid_mask);  % 单位: km²

% === 3. 按 100 米间隔创建高程分箱 (已修改) ===
% 按照您的要求，将分箱固定为 0 到 8500，间隔 100米
elevation_bins = 0:100:8500;
% 这将创建85个分箱：[0, 100), [100, 200), ..., [8400, 8500]

% === 4. 对 DEM 分类 (已修改) ===
% 使用 'discretize' 函数进行高效、准确的分箱
% 它将 dem_valid 中的值分配到 elevation_bins 定义的 85 个分箱中
% 落在 [0, 8500] 之外的值 (例如 <0 或 >8500) 将返回 NaN
dem_bin_indices = discretize(dem_valid, elevation_bins);

% 为了与第6步的循环 (results(i, 1) = elevation_bins(i)) 匹配
% 我们需要将索引 (1-85) 映射回高程分箱的起始值 (0, 100, ..., 8400)
dem_bins = nan(size(dem_valid)); % 初始化为 NaN
valid_indices_mask = ~isnan(dem_bin_indices); % 找到在 [0, 8500] 范围内的有效索引

% 映射：索引1 -> 0 (elevation_bins(1)), 索引2 -> 100 (elevation_bins(2)), ..., 索引85 -> 8400 (elevation_bins(85))
dem_bins(valid_indices_mask) = elevation_bins(dem_bin_indices(valid_indices_mask));

% === 5. 定义保护区掩码 ===
pa_mask = pa_valid > 0;   % 保护区区域

% === 6. 按高程统计面积 ===
% (此部分逻辑不变, 因为 elevation_bins 和 dem_bins 已经更新)
results = zeros(length(elevation_bins)-1, 4);
% 列：Elevation, TotalArea(km²), ProtectedArea(km²), Proportion(%)
for i = 1:length(elevation_bins)-1
    % mask_elev 将匹配 0, 100, 200, ..., 8400
    % 任何 <0 或 >8500 的像元在 dem_bins 中为 NaN, 不会被匹配
    mask_elev = (dem_bins == elevation_bins(i));
    
    % 当前高程带总面积 (km²)
    total_area = sum(area_valid(mask_elev), 'omitnan');
    
    % 当前高程带保护区面积 (km²)
    pa_area = sum(area_valid(mask_elev & pa_mask), 'omitnan');
    
    % 保存结果
    results(i, 1) = elevation_bins(i);
    results(i, 2) = total_area;
    results(i, 3) = pa_area;
    if total_area > 0
        results(i, 4) = pa_area / total_area * 100;  % 占比(%)
    else
        results(i, 4) = NaN; % 保持为 NaN, 避免在图中绘制为0
    end
end

% === 7. 绘图 ===
% (此部分逻辑不变, xlim 已经设置为 [0 8500])
figure;
yyaxis left
bar(results(:,1), results(:,4));
ylabel('保护区面积占比 (%)');
xlabel('高程 (m)');
grid on;

yyaxis right
plot(results(:,1), results(:,3), '-r', 'LineWidth', 1.5);
ylabel('保护区面积 (km²)');

xlim([0 8500]);  % ✅ 限定X轴范围
yyaxis left       % ✅ 切回左轴
ylim([0 100]);    % ✅ 左轴范围固定为 0–100%
yyaxis left       % (这个是多余的, 但不影响)

% === 8. 输出 Excel 文件 ===
output_filename = 'D:/37_Phd_thesis/0_Chapter2/3.5.3/LAI_L_elevation_social1.xlsx';
headers = {'Elevation_m', 'TotalArea_km2', 'Factor_km2', 'Factor_percent'};
results_table = array2table(results, 'VariableNames', headers);
writetable(results_table, output_filename);

disp('✅ 计算完成 (范围 0-8500m，Area.tif 单位 = km²)，结果已输出到 Excel。');