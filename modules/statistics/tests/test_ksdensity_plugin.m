%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
%=============================================================================
y = [3 1 4 1 5 9 2 6 5 3 5];
z = (1:40) .^ 1.3;
%=============================================================================
% plug-in bandwidth from the root of the fixed-point equation
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [3.46153501730197e-38, 0.476217807186086, 0.476217807186086], 1e-10);
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[f, xi, bw] = ksdensity(z, [0 2 4], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
ref = [0.00536927538905237, 0.0056794256581943, 0.00597906438001167];
asserts.isapprox(f, ref, 1e-10);
asserts.isapprox(bw, 23.4991170337576, 1e-10);
[f, xi, bw] = ksdensity([0.1 0.5 0.7 1.9 2.2 2.3 2.4 3.9 5 8 8.5 13], [0 2 4], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.0479067575313607, 0.0524375133044017, 0.0532015029452478], 1e-10);
asserts.isapprox(bw, 6.50959136830884, 1e-10);
[f, xi, bw] = ksdensity(sin(1:200)*3 + (1:200)/50, [0 2 4], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.116264910451421, 0.128924148395772, 0.116701777071236], 1e-10);
asserts.isapprox(bw, 1.1018734832529, 1e-10);
[~, ~, bw] = ksdensity(1:50, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 9.19435800609433, 1e-10);
[~, ~, bw] = ksdensity(1:100, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 14.4303761802471, 1e-10);
[~, ~, bw] = ksdensity(1:1000, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 46.4751657317154, 1e-10);
[f, xi, bw] = ksdensity(sqrt(2) * erfinv(2 * ((1:1000) - 0.5) / 1000 - 1), [0 1], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [0.382626679290302, 0.241560665601921], 1e-10);
asserts.isapprox(bw, 0.295127678933832, 1e-10);
[f, xi, bw] = ksdensity([sqrt(2) * erfinv(2 * ((1:300) - 0.5) / 300 - 1) - 3, ...
  sqrt(2) * erfinv(2 * ((1:300) - 0.5) / 300 - 1) + 3], [0 3], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [0.00796533963694216, 0.185627903648393], 1e-10);
asserts.isapprox(bw, 0.393334263990909, 1e-10);
[f, xi, bw] = ksdensity(mod((1:3000) * 0.618034, 1) .^ 2, [0.1 0.5], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [1.54998092935474, 0.763508798300364], 1e-10);
asserts.isapprox(bw, 0.00154960680032211, 1e-10);
[f, xi, bw] = ksdensity(y, 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 100]);
ref = [0.0105806039429592, 1.19800618339404e-09, 0.0222764230334061, 0.0222764230334074, ...
  4.67759757334663e-83, 0.00529030197147942];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-10);
asserts.isequal(size(xi), [1 100]);
ref = [0.771527988941904, 2.48000152876336, 4.18847506858481, 5.81152493141519, 7.51999847123664, ...
  9.2284720110581];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-10);
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
%=============================================================================
% small samples: a bounded minimum replaces the root
[f, xi, bw] = ksdensity([1 2 3 4], [0 2 4], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1.24326258979802e-123, 2.37641137683599, 2.37641137683599], 1e-10);
asserts.isapprox(bw, 0.0419689835996109, 1e-10);
[~, ~, bw] = ksdensity([0 1 2], 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0300486495598011, 1e-10);
[~, ~, bw] = ksdensity(1:5, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0539607093051773, 1e-10);
[~, ~, bw] = ksdensity(1:8, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 2.97486026063795, 1e-10);
[~, ~, bw] = ksdensity(unique(y), 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0873874422170287, 1e-10);
[~, ~, bw] = ksdensity([1 1 2], 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0177106482679886, 1e-10);
[f, xi, bw] = ksdensity([1 1 1 2], [1 2], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [16.0892468004665, 5.36308226682216], 1e-10);
asserts.isapprox(bw, 0.0185966884597978, 1e-10);
[f, xi, bw] = ksdensity([0 0 0 0 0 1 1 1 1 1], [0 1], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [10.0831101409363, 10.0831101409363], 1e-10);
asserts.isapprox(bw, 0.0197826997238566, 1e-10);
[~, ~, bw] = ksdensity([1 2 3 4 100], 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 5.24711539743497, 1e-10);
%=============================================================================
% scale and shift, duplicated data, weights and kernels
[~, ~, bw] = ksdensity(10 * y, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.761573370193653, 1e-10);
[~, ~, bw] = ksdensity(y + 100, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[~, ~, bw] = ksdensity([y y], 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in', 'Weights', 1:11);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1.73076750865098e-38, 0.5555874417171, 0.238108903593043], 1e-10);
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in', 'Kernel', 'box');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0.344591802722839, 0.344591802722839], 1e-10);
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'PLUG');
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[~, ~, bw] = ksdensity([y NaN], 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug-in', 'Kernel', @(z) exp(-abs(z)) / 2);
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
%=============================================================================
% finite support bounds replace the padded range
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in', 'Support', 'positive');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 1.18840414875256, 0.594202074376281], 1e-10);
asserts.isapprox(bw, 0.015258899960322, 1e-10);
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in', 'Support', [0 Inf]);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 1.18840414875256, 0.594202074376281], 1e-10);
asserts.isapprox(bw, 0.015258899960322, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug-in', 'Support', [0 10]);
asserts.isapprox(bw, 0.000559674328808978, 1e-10);
[f, xi, bw] = ksdensity(y, [2 4], 'Bandwidth', 'plug-in', 'Support', [0 10]);
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [40.5006516397595, 27.0004344265064], 1e-10);
asserts.isapprox(bw, 0.000559674328808978, 1e-10);
[f, xi, bw] = ksdensity(-y, [-2 -4], 'Bandwidth', 'plug-in', 'Support', [-10 0]);
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [40.5006516397595, 27.0004344265064], 1e-10);
asserts.isapprox(bw, 0.000559674328808978, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug-in', 'Support', 'positive', 'BoundaryCorrection', 'reflection');
asserts.isapprox(bw, 0.0780964958805149, 1e-10);
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in', 'Support', [-1 Inf], 'BoundaryCorrection', ...
  'reflection');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1.51874194025051e-26, 0.394675461524452, 0.394675461524452], 1e-10);
asserts.isapprox(bw, 0.0918919050513277, 1e-10);
[f, xi, bw] = ksdensity(mod((1:3000) * 0.618034, 1) .^ 2, [0.1 0.5], 'Bandwidth', 'plug-in', 'Support', ...
  [0 1]);
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [1.57925807549969, 0.703099550835466], 1e-10);
asserts.isapprox(bw, 0.166058630908599, 1e-10);
[f, xi, bw] = ksdensity(y + 20, [21 25], 'Bandwidth', 'plug-in', 'Support', [20.5 40]);
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [0.185911710473306, 0.0288806409628696], 1e-10);
asserts.isapprox(bw, 3.81107039790467, 1e-10);
%=============================================================================
% censoring: Kaplan-Meier event times and quartile spread
[f, xi, bw] = ksdensity(y, [0 2 4], 'Bandwidth', 'plug-in', 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(f), [1 3]);
ref = [1.24902431322213e-59, 0.597717709856945, 3.49726807702197e-59];
asserts.isapprox(f, ref, 1e-10);
asserts.isapprox(bw, 0.0606766027481, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug-in', 'Censoring', [0 0 0 0 0 0 0 0 0 0 1]);
asserts.isapprox(bw, 0.0947105480132078, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug-in', 'Censoring', [1 0 0 0 0 0 0 0 0 0 0]);
asserts.isapprox(bw, 0.096604522856372, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug-in', 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Weights', 1:11);
asserts.isapprox(bw, 0.0552644362192581, 1e-10);
[f, xi, bw] = ksdensity(1:100, [10 50], 'Bandwidth', 'plug-in', 'Censoring', mod(1:100, 7) == 0, ...
  'Function', 'cdf');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [0.107843352606158, 0.449030062393776], 1e-12);
asserts.isapprox(bw, 15.4458253542589, 1e-12);
%=============================================================================
% constant data give a zero bandwidth: no density and a step cdf
[f, xi, bw] = ksdensity([2 2 2], [0 2 4], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0, 0], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 100]);
asserts.isapprox(f([1 21 41 60 80 100]), [0, 0, 0, 0, 0, 0], 1e-10);
asserts.isequal(size(xi), [1 100]);
asserts.isapprox(xi([1 21 41 60 80 100]), [2, 2, 2, 2, 2, 2], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Function', 'cdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 1, 1], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity(5, [4 5 6], 'Bandwidth', 'plug-in');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0, 0], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[~, ~, bw] = ksdensity(5, 'Bandwidth', 'plug-in');
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [0 0.25 0.5 0.75 1], 'Bandwidth', 'plug-in', 'Function', 'icdf');
asserts.isequal(size(f), [1 5]);
asserts.isapprox(f, [-Inf, 2, 2, 2, Inf], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Function', 'survivor');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1, 0, 0], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Function', 'cumhazard');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, NaN, NaN], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Kernel', 'box', 'Function', 'cdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 1, 1], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], 'Bandwidth', 'plug-in', 'Function', 'cdf', 'NumPoints', 3);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1, 1, 1], 1e-10);
asserts.isapprox(bw, 0, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Support', 'positive');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 45.5125314368517, 0], 1e-10);
asserts.isapprox(bw, 0.00438277401637132, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Support', 'positive', 'Function', 'cdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0.5, 1], 1e-10);
asserts.isapprox(bw, 0.00438277401637132, 1e-10);
[f, xi, bw] = ksdensity([2 2 2], [1 2 3], 'Bandwidth', 'plug-in', 'Support', 'positive', ...
  'BoundaryCorrection', 'reflection', 'Function', 'cdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0.5, 1], 1e-10);
asserts.isapprox(bw, 0.0126460126775118, 1e-10);
%=============================================================================
% bandwidth method names may be abbreviated
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'normal');
asserts.isapprox(bw, 0.972136515114395, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'n');
asserts.isapprox(bw, 0.972136515114395, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'p');
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
[~, ~, bw] = ksdensity(y, 'Bandwidth', 'plug');
asserts.isapprox(bw, 0.0761573370193653, 1e-10);
%=============================================================================
% single data give a single bandwidth
[~, ~, bw] = ksdensity(single(y), 'Bandwidth', 'plug-in');
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, 0.076177716255188, 1e-6);
%=============================================================================
% root above the minimum search interval, support bounds and censoring
[~, ~, bw] = ksdensity(10 * y, 'Bandwidth', 'plug-in', 'Support', 'positive');
asserts.isapprox(bw, 1.5939238002084861, 1e-10);
[~, ~, bw] = ksdensity(y + 5, 'Bandwidth', 'plug-in', 'Support', 'positive', 'BoundaryCorrection', 'reflection');
asserts.isapprox(bw, 3.2674319549351325, 1e-10);
[~, ~, bw] = ksdensity(1:100, 'Bandwidth', 'plug-in', 'Support', 'positive');
asserts.isapprox(bw, 0.21363277684179668, 1e-10);
[~, ~, bw] = ksdensity(1:100, 'Bandwidth', 'plug-in', 'Support', [0 101], 'BoundaryCorrection', 'reflection');
asserts.isapprox(bw, 31.932619294767314, 1e-10);
[~, ~, bw] = ksdensity(1:100, 'Bandwidth', 'plug-in', 'Censoring', mod(1:100, 7) == 0);
asserts.isapprox(bw, 15.445825354258918, 1e-10);
[~, ~, bw] = ksdensity(single(1:100), 'Bandwidth', 'plug-in');
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, single(14.430375099182129), 1e-6);
[~, ~, bw] = ksdensity(single(sin(1:200) * 3 + (1:200) / 50), 'Bandwidth', 'plug-in');
asserts.isapprox(bw, single(1.101873517036438), 1e-6);
%=============================================================================
% errors
asserts.checkerror('ksdensity(y, ''Bandwidth'', ''plugin'')', sprintf(_('Unsupported %s.'), 'bandwidth method'));
msg = _('The plug-in bandwidth requires a finite and increasing binning range.');
asserts.checkerror('ksdensity(y / 100, ''Bandwidth'', ''plug-in'', ''Support'', ''positive'')', msg);
asserts.checkerror('ksdensity(y, ''Bandwidth'', ''plug-in'', ''Support'', [-Inf 10])', msg);
%=============================================================================
