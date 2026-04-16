clc; clear;

% 输入 NetCDF 文件
nc_file = 'D:\37_Phd_thesis\Ecological_data\9fcf40f514d74e337e59b73f212a794e\data_stream-moda.nc';

% 读取坐标和时间
lon = ncread(nc_file, 'longitude');     % 3600x1
lat = ncread(nc_file, 'latitude');      % 1801x1（递减）
time = ncread(nc_file, 'valid_time');   % 264x1 → 2001–2022，每月1个数据点

% 读取总降水变量（单位为米）
tp_raw = ncread(nc_file, 'tp');         % [lon, lat, time]

% 转置为 [lat, lon, time] 并翻转纬度
tp = permute(tp_raw, [2, 1, 3]);
tp = flip(tp, 1);
lat = flipud(lat);

% 地理参考
R = georasterref('RasterSize', [length(lat), length(lon)], ...
                 'Latlim', [min(lat), max(lat)], ...
                 'Lonlim', [min(lon), max(lon)], ...
                 'RasterInterpretation', 'cells');

% 年份和每月天数
years = 2001:2022;
month_days = [31,28,31,30,31,30,31,31,30,31,30,31];

% 输出文件夹
out_dir = 'D:\37_Phd_thesis\Ecological_data\Global_pre\';
if ~exist(out_dir, 'dir'); mkdir(out_dir); end

% 主循环：年累计降水
for y = 1:length(years)
    year = years(y);
    idx_start = (y - 1) * 12 + 1;
    idx_end   = y * 12;

    % 闰年判断（影响2月）
    days = month_days;
    if mod(year, 4) == 0 && (mod(year,100) ~= 0 || mod(year,400) == 0)
        days(2) = 29;
    end

    % 初始化年度累计降水
    annual_tp = zeros(length(lat), length(lon));

    % 每月乘以对应天数（m/day × 天数 → m），再转换为 mm
    for m = 1:12
        monthly = tp(:,:,idx_start + m - 1);
        monthly(monthly > 1e4) = NaN; % 过滤异常值
        annual_tp = annual_tp + monthly * days(m) * 1000; % 转为 mm
    end

    % 输出
    out_name = sprintf('%spre_%d.tif', out_dir, year);
    geotiffwrite(out_name, annual_tp, R);
end

disp('✅ 所有年累计降水（单位：mm）已保存完毕。');
