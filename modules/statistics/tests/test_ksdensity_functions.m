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
%=============================================================================
% cdf, survivor and cumulative hazard
[f, xi, bw] = ksdensity(y, 'Function', 'cdf');
asserts.isequal(size(f), [1 100]);
ref = [0.000247985786360396, 0.0958343497667564, 0.463363479014156, 0.851610911957164, 0.95902126474558, ...
  0.999877281997125];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Function', 'survivor');
asserts.isequal(size(f), [1 100]);
ref = [0.99975201421364, 0.904165650233244, 0.536636520985844, 0.148389088042836, 0.0409787352544199, ...
  0.000122718002875333];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Function', 'cumhazard');
asserts.isequal(size(f), [1 100]);
ref = [0.000248016539919948, 0.100742693968162, 0.622434283325515, 1.90791748166102, 3.1947019991557, ...
  9.00562149430978];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Function', 'PDF');
asserts.isequal(size(f), [1 100]);
ref = [0.000840249918293194, 0.100317770825515, 0.150362710680748, 0.0825029635569022, 0.0372437891777704, ...
  0.000414443479422107];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Function', 'cu');
asserts.isequal(size(f), [1 100]);
ref = [0.000248016539919948, 0.100742693968162, 0.622434283325515, 1.90791748166102, 3.1947019991557, ...
  9.00562149430978];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Function', 's');
asserts.isequal(size(f), [1 100]);
ref = [0.99975201421364, 0.904165650233244, 0.536636520985844, 0.148389088042836, 0.0409787352544199, ...
  0.000122718002875333];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi] = ksdensity(0, -6:0.25:6, 'Bandwidth', 1, 'Function', 'cdf');
asserts.isequal(size(f), [1 49]);
ref = [9.86587645037701e-10, 0.000232629079035525, 0.105649773666855, 0.894350226333145, 0.999767370920964, ...
  0.999999999013412];
asserts.isapprox(f([1 11 20 30 39 49]), ref, 1e-12);
asserts.isequal(size(xi), [1 49]);
asserts.isapprox(xi([1 11 20 30 39 49]), [-6, -3.5, -1.25, 1.25, 3.5, 6], 1e-12);
[f, xi] = ksdensity(0, -6:0.25:6, 'Bandwidth', 1, 'Function', 'survivor');
asserts.isequal(size(f), [1 49]);
ref = [0.999999999013412, 0.999767370920964, 0.894350226333145, 0.105649773666855, 0.00023262907903554, ...
  9.86587700424479e-10];
asserts.isapprox(f([1 11 20 30 39 49]), ref, 1e-12);
asserts.isequal(size(xi), [1 49]);
asserts.isapprox(xi([1 11 20 30 39 49]), [-6, -3.5, -1.25, 1.25, 3.5, 6], 1e-12);
[f, xi] = ksdensity(0, -6:0.25:6, 'Bandwidth', 1, 'Function', 'cumhazard');
asserts.isequal(size(f), [1 49]);
ref = [9.86587700911157e-10, 0.00023265614137682, 0.111657828472925, 2.24762567721432, 8.36606530834403, ...
  20.736768893835];
asserts.isapprox(f([1 11 20 30 39 49]), ref, 1e-12);
asserts.isequal(size(xi), [1 49]);
asserts.isapprox(xi([1 11 20 30 39 49]), [-6, -3.5, -1.25, 1.25, 3.5, 6], 1e-12);
[f, xi] = ksdensity(0, -3:0.25:3, 'Bandwidth', 1, 'Kernel', 'box', 'Function', 'cdf');
asserts.isequal(size(f), [1 25]);
asserts.isapprox(f([1 6 11 15 20 25]), [0, 0, 0.355662432702594, 0.644337567297406, 1, 1], 1e-12);
asserts.isequal(size(xi), [1 25]);
asserts.isapprox(xi([1 6 11 15 20 25]), [-3, -1.75, -0.5, 0.5, 1.75, 3], 1e-12);
[f, xi] = ksdensity(0, -3:0.25:3, 'Bandwidth', 1, 'Kernel', 'triangle', 'Function', 'cdf');
asserts.isequal(size(f), [1 25]);
ref = [0, 0.040773825021573, 0.316709188101402, 0.683290811898598, 0.959226174978427, 1];
asserts.isapprox(f([1 6 11 15 20 25]), ref, 1e-12);
asserts.isequal(size(xi), [1 25]);
asserts.isapprox(xi([1 6 11 15 20 25]), [-3, -1.75, -0.5, 0.5, 1.75, 3], 1e-12);
[f, xi] = ksdensity(0, -3:0.25:3, 'Bandwidth', 1, 'Kernel', 'epanechnikov', 'Function', 'cdf');
asserts.isequal(size(f), [1 25]);
ref = [0, 0.0328714240754346, 0.33508998665939, 0.664910013340609, 0.967128575924565, 1];
asserts.isapprox(f([1 6 11 15 20 25]), ref, 1e-12);
asserts.isequal(size(xi), [1 25]);
asserts.isapprox(xi([1 6 11 15 20 25]), [-3, -1.75, -0.5, 0.5, 1.75, 3], 1e-12);
[f, xi] = ksdensity(0, -3:0.5:3, 'Bandwidth', 1, 'Kernel', @(z) exp(-abs(z))/2, 'Function', 'cdf');
asserts.isequal(size(f), [1 13]);
ref = [0.024893534183932, 0.0676676416183064, 0.303265329856317, 0.303265329856317, 0.0676676416183064, ...
  0.024893534183932];
asserts.isapprox(f([1 3 6 8 11 13]), ref, 1e-12);
asserts.isequal(size(xi), [1 13]);
asserts.isapprox(xi([1 3 6 8 11 13]), [-3, -2, -0.5, 0.5, 2, 3], 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 2], 'Kernel', @(t) exp(-abs(t))/2, 'Function', 'survivor');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.955901621229073, 0.876642686679319, 0.876733282974417], 1e-12);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 1, 2], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
%=============================================================================
% cdf on a bounded support
[f, xi, bw] = ksdensity(y, 'Support', 'positive', 'Function', 'cdf');
asserts.isequal(size(f), [1 100]);
ref = [0.000245437955729298, 0.61959229372516, 0.934269269095247, 0.989027352327124, 0.998762225310194, ...
  0.999877281997125];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.432142993462354, 4.55220293645779, 8.67226287945323, 12.5863198252989, 16.7063797682943, ...
  20.8264397112898];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 10], 'Function', 'cdf');
asserts.isequal(size(f), [1 100]);
ref = [0.000245482312015805, 0.266751751601597, 0.536075046921686, 0.802563049343963, 0.907996897792551, ...
  0.999877281997125];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.297192686015978, 2.19731685328225, 4.09744102054852, 5.90255897945148, 7.80268314671775, ...
  9.70280731398402];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.429521752063947, 1e-12);
[f, xi, bw] = ksdensity(y, [-1 0 1 5 9.5 10 11], 'Support', [0 10], 'Function', 'cdf');
asserts.isequal(size(f), [1 7]);
ref = [0, 0, 0.0937456575635773, 0.67734916873253, 0.996276283281959, 1, 1];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [-1, 0, 1, 5, 9.5, 10, 11], 1e-12);
asserts.isapprox(bw, 0.429521752063947, 1e-12);
[f, xi, bw] = ksdensity(y, [-1 0 1 5 9.5 10 11], 'Support', [0 10], 'Function', 'survivor');
asserts.isequal(size(f), [1 7]);
ref = [1, 1, 0.906254342436423, 0.32265083126747, 0.00372371671804128, 0, 0];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [-1, 0, 1, 5, 9.5, 10, 11], 1e-12);
asserts.isapprox(bw, 0.429521752063947, 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 5 9.5 10], 'Support', [0 10], 'BoundaryCorrection', 'reflection', ...
  'Function', 'cdf');
asserts.isequal(size(f), [1 5]);
ref = [0, 0.104709065115746, 0.678122722656586, 0.97797716940517, 1];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 5]);
asserts.isapprox(xi, [0, 1, 5, 9.5, 10], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, [-1 0 0.5 1 2 5 11 12], 'Support', 'positive', 'BoundaryCorrection', ...
  'reflection', 'Function', 'cdf');
asserts.isequal(size(f), [1 8]);
ref = [0, 0, 0.0500460085804965, 0.104709065115746, 0.229167422263257, 0.67812272262593, 0.998197497778236, ...
  0.999907782660603];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 8]);
asserts.isapprox(xi, [-1, 0, 0.5, 1, 2, 5, 11, 12], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
%=============================================================================
% inverse cdf
[f, xi, bw] = ksdensity(y, 'Function', 'icdf');
asserts.isequal(size(f), [1 100]);
ref = [-0.577423845306678, 1.83461243520376, 3.28274248474641, 4.4969516676456, 5.76081867278098, ...
  10.1980451732031];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-9);
asserts.isequal(size(xi), [1 100]);
ref = [0.0099009900990099, 0.207920792079208, 0.405940594059406, 0.594059405940594, 0.792079207920792, ...
  0.99009900990099];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-9);
asserts.isapprox(bw, 0.972136515114395, 1e-9);
[f, xi, bw] = ksdensity(y, [0.1 0.5 0.9], 'Function', 'icdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.919199575341969, 3.91265954048045, 7.23488080921208], 1e-9);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.1, 0.5, 0.9], 1e-9);
asserts.isapprox(bw, 0.972136515114395, 1e-9);
[f, xi, bw] = ksdensity(y, [0.1 0.5 0.9], 'Support', 'positive', 'Function', 'icdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1.03242135284532, 3.76494676744032, 7.68280305316653], 1e-9);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.1, 0.5, 0.9], 1e-9);
asserts.isapprox(bw, 0.279666247374161, 1e-9);
[f, xi, bw] = ksdensity(y, [-1 2], 'Function', 'icdf');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [NaN, NaN], 1e-9);
asserts.isequal(size(xi), [1 2]);
asserts.isapprox(xi, [-1, 2], 1e-9);
asserts.isapprox(bw, 0.972136515114395, 1e-9);
[f, xi, bw] = ksdensity(y, 'Function', 'icdf', 'NumPoints', 7);
asserts.isequal(size(f), [1 7]);
ref = [1.1520928506117, 2.15684485145298, 3.06681444129702, 3.91265954048045, 4.68208903176362, ...
  5.45559093764685, 6.66062159471279];
asserts.isapprox(f, ref, 1e-9);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875], 1e-9);
asserts.isapprox(bw, 0.972136515114395, 1e-9);
[f, xi] = ksdensity(0, [0.001 0.1 0.5 0.9 0.999], 'Bandwidth', 1, 'Function', 'icdf');
asserts.isequal(size(f), [1 5]);
ref = [-3.09023230616781, -1.28155156554442, 0, 1.28155156554442, 3.09023230616782];
asserts.isapprox(f, ref, 1e-9);
asserts.isequal(size(xi), [1 5]);
asserts.isapprox(xi, [0.001, 0.1, 0.5, 0.9, 0.999], 1e-9);
[f, xi] = ksdensity([0 10], [0.001 0.1 0.3 0.5 0.7 0.9 0.999], 'Bandwidth', 1, 'Function', 'icdf');
asserts.isequal(size(f), [1 7]);
ref = [-2.87816173909548, -0.841621233572914, 0.2533471031358, 4.99999999999263, 9.7466528968642, ...
  10.8416212335664, 12.8781617390955];
asserts.isapprox(f, ref, 1e-9);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [0.001, 0.1, 0.3, 0.5, 0.7, 0.9, 0.999], 1e-9);
[f, xi] = ksdensity(0, [0 1], 'Bandwidth', 1, 'Function', 'icdf');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [-Inf, Inf], 1e-9);
asserts.isequal(size(xi), [1 2]);
asserts.isapprox(xi, [0, 1], 1e-9);
[f, xi, bw] = ksdensity(y, [0.01 0.5 0.99], 'Support', [0 10], 'Kernel', 'box', 'Function', 'icdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.542003604588518, 3.836693706487, 9.41448244646693], 1e-9);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.01, 0.5, 0.99], 1e-9);
asserts.isapprox(bw, 0.429521752063947, 1e-9);
[f, xi, bw] = ksdensity(y, [0.01 0.5 0.99], 'Kernel', 'box', 'Function', 'icdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [-0.498572954103262, 3.88603502732149, 10.3133560721354], 1e-9);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.01, 0.5, 0.99], 1e-9);
asserts.isapprox(bw, 0.972136515114395, 1e-9);
[f, xi, bw] = ksdensity(y, [0.2 0.5 0.8], 'Function', 'icdf', 'Support', 'positive');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [1.64518659857441, 3.76494676744032, 6.08623380425135], 1e-9);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.2, 0.5, 0.8], 1e-9);
asserts.isapprox(bw, 0.279666247374161, 1e-9);
[f, xi, bw] = ksdensity(y, [0.1 0.5 0.9], 'Support', [0 10], 'BoundaryCorrection', 'reflection', ...
  'Function', 'icdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.958938282444068, 3.91265979529607, 7.23472797244314], 1e-9);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.1, 0.5, 0.9], 1e-9);
asserts.isapprox(bw, 0.972136515114395, 1e-9);
%=============================================================================
% right censoring weighs the data with the Kaplan-Meier jumps
[f, xi, bw] = ksdensity(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(f), [1 101]);
ref = [0.000556238649664614, 0.0121491271949081, 0.0647079217157532, 0.116819370454597, 0.13674803604568, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-3.63808533520126, -1.69099738869596, 0.25609055780935, 2.20317850431466, 4.15026645081996, 6];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.54602844506709, 1e-12);
[f, xi, bw] = ksdensity(y, 'Weights', 1:11, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(f), [1 101]);
ref = [0.000337747104082582, 0.00974246656382104, 0.0577775121345985, 0.112588305904947, 0.163880428188562, ...
  0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-2.91031662990069, -1.11025266426418, 0.689811301372318, 2.48987526700882, 4.28993923264532, 6];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.30343887663356, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', 'positive', 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(f), [1 101]);
ref = [0.00745548632324597, 0.165784440861992, 0.138957377211695, 0.119169337162797, 0.0949425417159442, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [0.20628327465071, 1.3767310979536, 2.54717892125648, 3.71762674455937, 4.88807456786226, 6];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 0.526168311713363, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [0 0 1 0 0 0 0 0 0 0 0]);
asserts.isequal(size(f), [1 100]);
ref = [0.000566025830305356, 0.0524778964710211, 0.131076205153375, 0.0857344620687751, 0.0232311516430297, ...
  0.000319507697971594];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-3.54137366045278, -0.0903135956233712, 3.36074646920603, 6.63925353079397, 10.0903135956234, ...
  13.5413736604528];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.51379122015093, 1e-12);
[f, xi, bw] = ksdensity([1 2 3 4 5 6], 'Censoring', [0 1 1 1 1 1]);
asserts.isequal(size(f), [1 101]);
ref = [0.000738641401989668, 0.00378703869084924, 0.0134985657914403, 0.0334938487901982, ...
  0.0587450009068751, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-2, -1.39393939393939, -0.787878787878788, -0.181818181818182, 0.424242424242424, 1];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity([1 2 3 4 5 6], 'Censoring', [0 0 1 1 1 1]);
asserts.isequal(size(f), [1 101]);
ref = [0.000818227862842186, 0.00713020446101776, 0.0327266852606281, 0.0826562511526169, ...
  0.122897326033599, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-1.76632373444518, -1.00545025273909, -0.244576771032988, 0.51629671067311, 1.27717019237921, 2];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 0.922107911481728, 1e-12);
[f, xi, bw] = ksdensity(y, [0 2 4 6 8 10], 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(f), [1 6]);
ref = [0.05582855283515, 0.113423005952585, 0.13606344337235, 0.104894826710644, 0.0267541187078339, 0];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 6]);
asserts.isapprox(xi, [0, 2, 4, 6, 8, 10], 1e-12);
asserts.isapprox(bw, 1.54602844506709, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Support', [0 10], 'BoundaryCorrection', ...
  'reflection');
asserts.isequal(size(f), [1 101]);
ref = [0, 0.116290209162818, 0.124607537420156, 0.134008596822435, 0.202649089899959, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [0, 1.21212121212121, 2.42424242424242, 3.63636363636364, 4.84848484848485, 6];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.54602844506709, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Kernel', 'box');
asserts.isequal(size(f), [1 100]);
ref = [0.0339491736233031, 0.0509237604349546, 0.0848729340582577, 0.145981446580203, 0.132401777130882, ...
  0.0814780166959274];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.6777998168029, -0.126729146741711, 1.42434152331948, 2.89785865987761, 4.44892932993881, 6];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.54602844506709, 1e-12);
[f, xi, bw] = ksdensity([1 1 1 2 5], 'Censoring', [0 0 0 1 1]);
asserts.isequal(size(f), [1 101]);
ref = [0.00265910904716281, 0.0136333392870573, 0.048594836849185, 0.120577855644714, 0.21148200326475, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-2, -1.39393939393939, -0.787878787878788, -0.181818181818182, 0.424242424242424, 1];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'NumPoints', 5);
asserts.isequal(size(f), [1 6]);
ref = [0.000556238649664614, 0.0203910448568925, 0.0946789626994004, 0.133051354410929, 0.104894826710644, ...
  0];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 6]);
ref = [-3.63808533520126, -1.22856400140095, 1.18095733239937, 3.59047866619968, 6, 6];
asserts.isapprox(xi, ref, 1e-12);
asserts.isapprox(bw, 1.54602844506709, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [1 0 0 0 0 0 0 0 0 0 0]);
asserts.isequal(size(f), [1 100]);
ref = [0.000552503523209258, 0.048329520542418, 0.13127723150773, 0.0878176444940415, 0.0217411384617689, ...
  0.000303186221439391];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-3.65343352999642, -0.157096750199885, 3.33924002959665, 6.66075997040335, 10.1570967501999, ...
  13.6534335299964];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.55114450999881, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [NaN 0 0 0 0 0 0 0 0 0 0]);
asserts.isequal(size(f), [1 100]);
ref = [0.000630191536226038, 0.0566958952007649, 0.13302521493215, 0.0836853326274523, 0.0219312646522118, ...
  0.000298285092151926];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-3.45880323026273, -0.041104955409101, 3.37659331944453, 6.62340668055547, 10.0411049554091, ...
  13.4588032302627];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.48626774342091, 1e-12);
%=============================================================================
% mass beyond the last uncensored value
[f, xi, bw] = ksdensity(1:6, 'Censoring', [0 0 0 0 0 1]);
asserts.isequal(size(f), [1 101]);
ref = [0.000502504786408504, 0.0082184488908247, 0.0481230048900142, 0.116455342482985, 0.147507277688574, ...
  0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-4.12181993585826, -2.27902802962427, -0.436236123390277, 1.40655578284372, 3.24934768907771, 5];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.70727331195275, 1e-12);
[f, xi, bw] = ksdensity(1:6, [0 3 5 5.5 6 7], 'Censoring', [0 0 0 0 0 1]);
asserts.isequal(size(f), [1 6]);
ref = [0.0637702355726603, 0.146904505017249, 0.133225994179543, 0.129078143804885, 0.127540471145321, 0];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 6]);
asserts.isapprox(xi, [0, 3, 5, 5.5, 6, 7], 1e-12);
asserts.isapprox(bw, 1.70727331195275, 1e-12);
[f, xi, bw] = ksdensity(1:6, [0 3 5 5.5 6 7], 'Censoring', [0 0 0 0 0 1], 'Function', 'cdf');
asserts.isequal(size(f), [1 6]);
ref = [0.0750746468714213, 0.418581569286411, 0.703815646716259, 0.769304129556536, 0.833333333333333, ...
  0.833333333333333];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 6]);
asserts.isapprox(xi, [0, 3, 5, 5.5, 6, 7], 1e-12);
asserts.isapprox(bw, 1.70727331195275, 1e-12);
[f, xi, bw] = ksdensity(1:6, 'Censoring', [0 0 0 0 0 1], 'Kernel', 'box');
asserts.isequal(size(f), [1 101]);
ref = [0.0281809140315316, 0.0563618280630632, 0.0845427420945948, 0.140904570157658, 0.140904570157658, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-1.95708411870856, -0.551612579575517, 0.853858959557526, 2.25933049869057, 3.66480203782361, 5];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.70727331195275, 1e-12);
[f, xi, bw] = ksdensity(1:6, 'Censoring', [0 0 0 0 0 1], 'Support', 'positive');
asserts.isequal(size(f), [1 101]);
ref = [0.00825536775864761, 0.202489495239201, 0.179086603718766, 0.14991201168423, 0.124886798021227, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [0.140075875001713, 1.12187872853672, 2.10368158207173, 3.08548443560674, 4.06728728914174, 5];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 0.655190346294831, 1e-12);
[f, xi, bw] = ksdensity(1:6, 'Censoring', [0 0 0 0 0 1], 'Support', [0 7], 'BoundaryCorrection', ...
  'reflection');
asserts.isequal(size(f), [1 101]);
ref = [0, 0.277197385783238, 0.276800117201949, 0.251188353885342, 0.207070206439381, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [0, 1.01010101010101, 2.02020202020202, 3.03030303030303, 4.04040404040404, 5];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.70727331195275, 1e-12);
[f, xi, bw] = ksdensity(1:6, [0.5 3 5 5.5 6 6.5 7], 'Censoring', [0 0 0 0 0 1], 'Support', [0 7], ...
  'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [1 7]);
ref = [0.129078312820068, 0.252303998282296, 0.167490088551248, 0.154874012177464, 0.150448082165182, 0, 0];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [0.5, 3, 5, 5.5, 6, 6.5, 7], 1e-12);
asserts.isapprox(bw, 1.70727331195275, 1e-12);
[f, xi, bw] = ksdensity([1 2 3 6 4 5], 'Censoring', [0 0 0 1 0 1]);
asserts.isequal(size(f), [1 101]);
ref = [0.000487961843514177, 0.00601063704586481, 0.0332559894217229, 0.0891108424879288, ...
  0.130329542082982, 0];
asserts.isapprox(f([1 21 41 61 81 101]), ref, 1e-12);
asserts.isequal(size(xi), [1 101]);
ref = [-4.3555775061839, -2.66758205038917, -0.979586594594444, 0.708408861200284, 2.39640431699501, 4];
asserts.isapprox(xi([1 21 41 61 81 101]), ref, 1e-12);
asserts.isapprox(bw, 1.7851925020613, 1e-12);
[f, xi, bw] = ksdensity(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Function', 'icdf');
asserts.isequal(size(f), [1 100]);
ref = [-1.57756106451024, 1.74380919506117, 3.37747740798084, 4.76689122493603, 6.48231829680439, NaN];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-9);
asserts.isequal(size(xi), [1 100]);
ref = [0.0099009900990099, 0.207920792079208, 0.405940594059406, 0.594059405940594, 0.792079207920792, ...
  0.99009900990099];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-9);
asserts.isapprox(bw, 1.54602844506709, 1e-9);
[f, xi, bw] = ksdensity(1:6, [0.1 0.3 0.5 0.7 0.8 0.85 0.9], 'Censoring', [0 0 0 0 0 1], 'Function', 'icdf');
asserts.isequal(size(f), [1 7]);
ref = [0.353423568397179, 2.17026578293429, 3.55267023886052, 4.97139099792241, 5.7389373616573, NaN, NaN];
asserts.isapprox(f, ref, 1e-9);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [0.1, 0.3, 0.5, 0.7, 0.8, 0.85, 0.9], 1e-9);
asserts.isapprox(bw, 1.70727331195275, 1e-9);
%=============================================================================
% single inverse cdf
[f, xi, bw] = ksdensity(single(y), 'Function', 'icdf', 'NumPoints', 3);
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [2.15684485435486, 3.91265988349915, 5.45559120178223], 1e-6);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0.25, 0.5, 0.75], 1e-6);
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, 0.972136557102203, 1e-6);
[f, xi, bw] = ksdensity(y, single([0.2 0.5]), 'Function', 'icdf');
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [1.77271795272827, 3.91265940666199], 1e-6);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [1 2]);
asserts.isapprox(xi, [0.200000002980232, 0.5], 1e-6);
asserts.isapprox(bw, 0.972136515114395, 1e-6);
%=============================================================================
