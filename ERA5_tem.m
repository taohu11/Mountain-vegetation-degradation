clc; clear all;

% 输入路径（温度 NetCDF 文件）
nc_file = 'D:\37_Phd_thesis\Ecological_data\9fcf40f514d74e337e59b73f212a794e\data_stream-moda.nc';

% 读取经纬度和时间
lon = ncread(nc_file, 'longitude');     % 3600x1
lat = ncread(nc_file, 'latitude');      % 1801x1（北到南）
time = ncread(nc_file, 'valid_time');   % 264x1，22年 × 12个月

% 读取温度数据（单位：K）
t2m = ncread(nc_file, 't2m');           % [lon, lat, time] → [3600,1801,264]

% 转换维度为 [lat, lon, time] 并翻转纬度
t2m = permute(t2m, [2, 1, 3]);          % [lat, lon, time]
t2m = flip(t2m, 1);                     % 纬度方向翻转
lat = flipud(lat);                      % 匹配纬度顺序

% 创建地理参考对象
R = georasterref('RasterSize', [length(lat), length(lon)], ...
                 'Latlim', [min(lat), max(lat)], ...
                 'Lonlim', [min(lon), max(lon)], ...
                 'RasterInterpretation', 'cells');

% 年份设置
years = 2001:2022;

% 输出路径
out_dir = 'D:\37_Phd_thesis\Ecological_data\Global_pre\';
if ~exist(out_dir, 'dir'); mkdir(out_dir); end

% 主循环：每年平均
for y = 1:length(years)
    year = years(y);
    idx_start = (y - 1) * 12 + 1;
    idx_end   = y * 12;

    % 提取该年的12个月温度数据，并计算平均（单位 °C）
    annual_temp = mean(t2m(:,:,idx_start:idx_end), 3) - 273.15;

    % 输出文件名
    filename = sprintf('%stemp_mean_%d.tif', out_dir, year);
    geotiffwrite(filename, annual_temp, R);
end

disp('✅ 年均温度 GeoTIFF 已写出完毕（单位：°C，2001–2022）。');
