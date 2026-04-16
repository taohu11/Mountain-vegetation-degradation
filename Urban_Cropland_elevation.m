clear;
clc;

% 1. 读取栅格数据
[dem, R_dem] = readgeoraster('D:/37_Phd_thesis/0_Chapter2/Elevation_change/Dem.tif');  % DEM数据
[sen, R_sen] = readgeoraster('D:/37_Phd_thesis/0_Chapter2/Elevation_change/Urban_expansion.tif'); % SEN数据
[area_raster, R_area] = readgeoraster('D:/37_Phd_thesis/0_Chapter2/Elevation_change/Area.tif'); % 面积数据

% 2. 去除无效数据
valid_mask = ~isnan(dem) & ~isnan(sen) & ~isnan(area_raster) & ...
             dem > -1000 & sen > -1000 & area_raster > -10000;
dem_valid = dem(valid_mask);
sen_valid = sen(valid_mask);
area_valid = area_raster(valid_mask);

% 3. 按100米间隔创建高程分类
elevation_bins = 0:100:8500; 

% 4. 对DEM进行分类
dem_bin_indices = discretize(dem_valid, elevation_bins);
dem_bins = nan(size(dem_valid));
valid_indices_mask = ~isnan(dem_bin_indices);
dem_bins(valid_indices_mask) = elevation_bins(dem_bin_indices(valid_indices_mask));

% 5. 筛选掩码 (已修改)
% 掩码1 (分子): 城市扩张区域 (sen == 1)
sen_1_mask = sen_valid == 1;
% 掩码2 (分母): 城市扩张(1) + 未扩张(0) 的总区域
sen_0_1_mask = sen_valid == 0 | sen_valid == 1;

% 6. 计算每个高程分箱内的面积和占比 (已修改)
results = zeros(length(elevation_bins)-1, 4);  % 列: 1.高程, 2.扩张面积, 3.占比, 4.总面积

for i = 1:length(elevation_bins)-1
    % 当前高程分箱掩码
    mask_elev = (dem_bins == elevation_bins(i));  
    
    % --- 计算分子 ---
    % 城市扩张面积 (SEN == 1)
    numerator_mask = mask_elev & sen_1_mask;
    expansion_area = sum(area_valid(numerator_mask), 'omitnan');
    
    % --- 计算分母 ---
    % 总面积 (SEN == 0 或 SEN == 1)
    denominator_mask = mask_elev & sen_0_1_mask;
    total_0_1_area = sum(area_valid(denominator_mask), 'omitnan');
    
    % --- 存储结果 ---
    results(i, 1) = elevation_bins(i);
    results(i, 2) = expansion_area; % 分子 (sen=1的面积)
    
    % 计算占比
    if total_0_1_area == 0
        results(i, 3) = 0; % 避免除以零
    else
        % 占比 = (sen=1的面积) / (sen=0或1的面积) * 100
        results(i, 3) = (expansion_area / total_0_1_area) * 100;  
    end
    
    results(i, 4) = total_0_1_area; % 分母 (sen=0或1的总面积)
end

% 7. 绘图 (已修改)
figure;
% 绘制城市扩张面积随高程的变化
plot(results(:,1), results(:,2), '-o'); 
title('不同高程下城市扩张 (SEN == 1) 的总面积变化 (0-8500m)');
xlabel('高程 (m)');
ylabel('城市扩张总面积 (m²)');
grid on;

% 您可能还想绘制“占比”随高程的变化
% figure;
% plot(results(:,1), results(:,3), '-r*'); 
% title('不同高程下城市扩张面积占比 (%) (0-8500m)');
% xlabel('高程 (m)');
% ylabel('扩张面积占比 (%)');
% grid on;


% 8. 输出到 Excel 文件 (已修改)
output_filename = 'D:/37_Phd_thesis/0_Chapter2/Elevation_change/Urban_expansion.xlsx';
% 更新表头以匹配新的计算内容
headers = {'Elevation', 'ValuePerPixel', 'Proportion', 'Total_Area_0_and_1_m2'}; 
results_table = array2table(results, 'VariableNames', headers);
writetable(results_table, output_filename);

disp('计算完成，Excel 文件已保存。');