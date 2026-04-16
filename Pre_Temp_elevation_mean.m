clear;
clc;

% === 1. 读取栅格数据 ===
% 注意：我将变量名 precip 改为了 pop，以符合您的文件名 (Pop_mean)
[dem, R_dem] = readgeoraster('D:/37_Phd_thesis/0_Chapter2/Human/Dem_Pop_mean_mountain_clip.tif'); 
[pop, R_pop] = readgeoraster('D:/37_Phd_thesis/0_Chapter2/Graze/Graze_total_mountain_pro_clip.tif');

% === 2. 去除无效数据 ===
% 筛选条件：非NaN，且DEM > -1000 (通常去掉背景值)
valid_mask = ~isnan(dem) & ~isnan(pop) & dem > -1000;
dem_valid = dem(valid_mask);
pop_valid = pop(valid_mask);

% === 3. 按 100 米间隔创建高程分箱 (0-8500m) ===
% edges 定义了分箱的边界：0, 100, 200, ..., 8500
edges = 0:100:8500; 

% === 4. 对 DEM 分类 (优化版) ===
% 使用 discretize 快速计算每个像元属于哪个分箱
% bin_indices 中的值 1 代表 [0, 100), 2 代表 [100, 200), 等等
[bin_indices] = discretize(dem_valid, edges);

% === 5. 计算每个高程分箱内的平均值 ===
% 结果矩阵：行数 = 分箱数量(85个), 列数 = 2 (高程, 平均值)
num_bins = length(edges) - 1;
results = zeros(num_bins, 2); 

for i = 1:num_bins
    % 找到属于当前分箱 (第 i 组) 的所有像元
    mask_current_bin = (bin_indices == i);
    
    % 提取对应的人口数据
    pop_in_bin = pop_valid(mask_current_bin);
    
    % 计算平均值 (忽略 NaN)
    if ~isempty(pop_in_bin)
        mean_val = mean(pop_in_bin, 'omitnan');
    else
        mean_val = NaN; % 如果该高度带没有数据，记为 NaN
    end
    
    % 存储结果
    results(i, 1) = edges(i);   % 高程起点 (例如 0, 100, ...)
    results(i, 2) = mean_val;   % 平均值
end

% === 6. 绘图 ===
figure;
plot(results(:,1), results(:,2), '-o', 'LineWidth', 1.5, 'MarkerSize', 4);
xlabel('高程 (m)');
ylabel('平均值 (Mean Value)');
title('不同高程带的人口平均值分布 (0-8500m)');
xlim([0 8500]); % 强制 X 轴范围
grid on;

% === 7. 输出到 Excel 文件 ===
output_filename = 'D:/37_Phd_thesis/0_Chapter2/Graze/Graze_mean_elevation.xlsx';
% 修改表头名称以匹配数据内容
headers = {'Elevation_m', 'Mean_Value'}; 
results_table = array2table(results, 'VariableNames', headers);
writetable(results_table, output_filename);

disp('✅ 计算完成 (范围 0-8500m)，结果已输出到 Excel。');