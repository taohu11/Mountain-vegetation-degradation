clear;
clc;

% 1. 读取栅格数据
[dem, R_dem] = readgeoraster('D:/37_Phd_thesis/0_Chapter1/Addition_vegetation_area/Income/L_Dem_Vegetion_kNDVI_p_01_clip.tif');  
[sen, R_sen] = readgeoraster('D:/37_Phd_thesis/0_Chapter1/Addition_vegetation_area/Income/L_Vegetation_kNDVI_p_01.tif'); 
[area_raster, R_area] = readgeoraster('D:/37_Phd_thesis/0_Chapter1/Addition_vegetation_area/Income/L_Area_Vegetion_kNDVI_p_01_clip.tif');

% 2. 去除无效数据
valid_mask = ~isnan(dem) & ~isnan(sen) & ~isnan(area_raster) & ...
             dem > -1000 & sen > -1000 & area_raster > -10000;

dem_valid = dem(valid_mask);
sen_valid = sen(valid_mask);
area_valid = area_raster(valid_mask);

% 3. 按100米间隔创建高程分类
min_elev = floor(min(dem_valid(:)));
max_elev = ceil(max(dem_valid(:)));
elevation_bins = min_elev:100:max_elev;

% 4. 对 DEM 进行分箱分类
dem_bins = zeros(size(dem_valid));
for i = 1:length(elevation_bins)-1
    dem_bins(dem_valid >= elevation_bins(i) & dem_valid < elevation_bins(i+1)) = elevation_bins(i);
end

% 5. SEN == 1 区域
sen_mask = sen_valid == 1;

% 6. 计算每个高程分箱内面积 + 占比
results = zeros(length(elevation_bins)-1, 3);  
% 第一列：Elevation  
% 第二列：SEN=1 总面积  
% 第三列：Proportion（占比）

for i = 1:length(elevation_bins)-1
    mask_elev = (dem_bins == elevation_bins(i));  

    % 当前高程分箱的全部面积
    total_area_bin = sum(area_valid(mask_elev), 'omitnan');

    % SEN=1 且处于该高程分箱的区域
    selected_area = mask_elev & sen_mask;
    area_sen1 = sum(area_valid(selected_area), 'omitnan');

    % 结果存储
    results(i,1) = elevation_bins(i);   % Elevation
    results(i,2) = area_sen1;           % SEN=1 Area
    results(i,3) = area_sen1 / total_area_bin;  % Proportion
end

% 7. 绘图（可选择绘制比例）
figure;
plot(results(:,1), results(:,3), '-o', 'LineWidth', 1.5);
title('不同高程下 SEN=1 占比变化');
xlabel('高程 (m)');
ylabel('占比');
grid on;

% 8. 输出 Excel 文件
output_filename = 'D:/37_Phd_thesis/0_Chapter1/Addition_vegetation_area/Income/L_vegetation_degradation.xlsx';
headers = {'Elevation', 'Area_SEN1', 'Proportion'};
results_table = array2table(results, 'VariableNames', headers);
writetable(results_table, output_filename);
