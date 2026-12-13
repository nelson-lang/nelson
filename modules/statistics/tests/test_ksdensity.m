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
asserts.isequal(nargin('ksdensity'), -3);
asserts.isequal(nargout('ksdensity'), 3);
%=============================================================================
y = [3 1 4 1 5 9 2 6 5 3 5];
%=============================================================================
% default bandwidth from the median absolute deviation, 100-point grid
[f, xi, bw] = ksdensity(y);
asserts.isequal(size(f), [1 100]);
ref = [0.000840249918293194, 0.100317770825515, 0.150362710680748, 0.0825029635569022, 0.0372437891777704, ...
  0.000414443479422107];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y');
asserts.isequal(size(f), [1 100]);
ref = [0.000840249918293194, 0.100317770825515, 0.150362710680748, 0.0825029635569022, 0.0372437891777704, ...
  0.000414443479422107];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'NumPoints', 5);
asserts.isequal(size(f), [1 5]);
ref = [0.000840249918293194, 0.123215632596555, 0.165211754206723, 0.0336667138644979, 0.000414443479422108];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 5]);
ref = [-1.91640954534318, 1.54179522732841, 5, 8.45820477267159, 11.9164095453432];
asserts.isapprox(xi, ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Function', 'pdf', 'NumPoints', 1);
asserts.isapprox(f, 0.000414443479422108, 1e-12);
asserts.isapprox(xi, 11.9164095453432, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'NumPoints', 0);
asserts.isequal(size(f), [1 0]);
asserts.isequal(size(xi), [1 0]);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
%=============================================================================
% constant data, zero median absolute deviation, one sample, NaN values
[f, xi, bw] = ksdensity([2 2 2]);
asserts.isequal(size(f), [1 100]);
ref = [0.00443184841193801, 0.0806857085231637, 0.338007590643616, 0.338007590643616, 0.0806857085231636, ...
  0.00443184841193801];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1, 0.212121212121212, 1.42424242424242, 2.57575757575758, 3.78787878787879, 5];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity([1 1 1 1 5]);
asserts.isequal(size(f), [1 100]);
ref = [0.00115705434600778, 0.0329802771301016, 0.11422105918671, 0.0676183294596004, 0.010035281813536, ...
  0.000298571133577592];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-8.21244679129706, -3.68216525945986, 0.848116272377332, 5.15188372762267, 9.68216525945986, ...
  14.2124467912971];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 3.07081559709902, 1e-12);
[f, xi, bw] = ksdensity(3);
asserts.isequal(size(f), [1 100]);
ref = [0.00443184841193801, 0.0806857085231637, 0.338007590643616, 0.338007590643616, 0.0806857085231636, ...
  0.00443184841193801];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0, 1.21212121212121, 2.42424242424242, 3.57575757575758, 4.78787878787879, 6];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity([1 NaN 2 4 7]);
asserts.isequal(size(f), [1 100]);
ref = [0.000720444517096514, 0.0452299465456229, 0.134981552380608, 0.0877573452125444, 0.0313812707527661, ...
  0.000621620485331409];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-4.3555775061839, -0.979586594594443, 2.39640431699501, 5.60359568300499, 8.97958659459444, ...
  12.3555775061839];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.7851925020613, 1e-12);
[f, xi, bw] = ksdensity([1 2 Inf]);
asserts.isequal(size(f), [1 100]);
asserts.isapprox(f([1 21 41 60 80 100]), [0.0012510736282587, 0, 0, 0, 0, 0], 1e-12);
asserts.isequal(size(xi), [1 100]);
asserts.isapprox(xi([1 21 41 60 80 100]), [-2.78183691808982, Inf, Inf, Inf, Inf, Inf], 1e-12);
asserts.isapprox(bw, 1.26061230602994, 1e-12);
%=============================================================================
% evaluation points keep their shape and class
[f, xi, bw] = ksdensity(y, [0 2 4]);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.0490996613776175, 0.130684357909407, 0.156831636160181], 1e-12);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 2, 4], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, [0; 2; 4]);
asserts.isequal(size(f), [3 1]);
asserts.isapprox(f, [0.0490996613776175; 0.130684357909407; 0.156831636160181], 1e-12);
asserts.isequal(size(xi), [3 1]);
asserts.isapprox(xi, [0; 2; 4], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, [NaN 1 2]);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0.105925395117567, 0.130684357909407], 1e-12);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [NaN, 1, 2], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 3);
asserts.isapprox(f, 0.14136515881943, 1e-12);
asserts.isapprox(xi, 3, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
%=============================================================================
% weights are normalized, zero weights keep their point
[f, xi, bw] = ksdensity(y, 'Weights', 1:11);
asserts.isequal(size(f), [1 100]);
ref = [0.000427648386525065, 0.0658213797730491, 0.146249285005488, 0.110308507603863, 0.0373208559094073, ...
  0.000414443592508291];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Weights', [0 1 1 1 1 1 1 1 1 1 2]);
asserts.isequal(size(f), [1 100]);
ref = [0.0008401457067114, 0.0968769919649963, 0.135684137387473, 0.0970834574635036, 0.0372484441400325, ...
  0.000414443479802457];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity([0 1], [0 1], 'Bandwidth', 1, 'Weights', [1 3]);
asserts.isequal(size(f), [1 2]);
asserts.isapprox(f, [0.281213613489716, 0.35969939143086], 1e-12);
asserts.isequal(size(xi), [1 2]);
asserts.isapprox(xi, [0, 1], 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity([1 2 3 4], 'Weights', [0.1 0.2 0.3 0.4]);
asserts.isequal(size(f), [1 100]);
ref = [0.000416245683264462, 0.0232641752232716, 0.154564707136068, 0.249523619606713, 0.0707249211728005, ...
  0.00155382209135708];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-2.5703850041226, -0.521744598416498, 1.5268958072896, 3.4731041927104, 5.5217445984165, ...
  7.5703850041226];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.19012833470753, 1e-12);
[f, xi, bw] = ksdensity([1 2 3 4], 'Weights', [1 NaN 1 1]);
asserts.isequal(size(f), [1 100]);
ref = [0.00117478455028367, 0.046616554235347, 0.163672797984319, 0.209456900712975, 0.056634328948976, ...
  0.0012511283912969];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-2.78183691808982, -0.647761395629285, 1.48631412683125, 3.51368587316875, 5.64776139562928, ...
  7.78183691808982];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.26061230602994, 1e-12);
[f, xi, bw] = ksdensity([5 5 5 5], 'Weights', [1 2 3 4]);
asserts.isequal(size(f), [1 100]);
ref = [0.00443184841193801, 0.0806857085231636, 0.338007590643616, 0.338007590643616, 0.0806857085231636, ...
  0.00443184841193801];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [2, 3.21212121212121, 4.42424242424242, 5.57575757575758, 6.78787878787879, 8];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity(1:20, 'Weights', [ones(1,19) 100]);
asserts.isequal(size(f), [1 100]);
ref = [1.61590907784094e-05, 0.0018202208526965, 0.00807708270463075, 0.0448878082235889, ...
  0.0532432606585693, 0.000871035498506705];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-11.9387122124393, -2.87256586397899, 6.19358048448135, 14.8064195155187, 23.872565863979, ...
  32.9387122124393];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 4.31290407081311, 1e-12);
[f, xi, bw] = ksdensity(y, 'Weights', zeros(1,11));
asserts.isequal(size(f), [1 100]);
asserts.isapprox(f([1 21 41 60 80 100]), [0, 0, 0, 0, 0, 0], 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Weights', -ones(1,11));
asserts.isequal(size(f), [1 100]);
ref = [0.000840249918293194, 0.100317770825515, 0.150362710680748, 0.0825029635569022, 0.0372437891777704, ...
  0.000414443479422107];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(1:3, 'Weights', [1 0 0]);
asserts.isequal(size(f), [1 100]);
ref = [0.00351563156312132, 0.107838573004203, 0.315793788580617, 0.0994937176055892, 0.00298641063589819, ...
  8.55779861508383e-06];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-2.78183691808982, -0.849781597649487, 1.08227372279084, 2.91772627720916, 4.84978159764949, ...
  6.78183691808982];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.26061230602994, 1e-12);
%=============================================================================
% kernels with unit variance, names may be abbreviated
[f, xi, bw] = ksdensity(y, 'Kernel', 'box');
asserts.isequal(size(f), [1 100]);
ref = [0.0539907587999321, 0.13497689699983, 0.161972276399796, 0.107981517599864, 0.026995379399966, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-0.683789836071081, 1.61269090577582, 3.90917164762272, 6.09082835237728, 8.38730909422418, ...
  10.6837898360711];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Kernel', 'triangle');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.113882644006731, 0.153920815322822, 0.0927125092194898, 0.0350181900220126, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.38123842235769, 1.19703972808986, 3.77531787853741, 6.22468212146259, 8.80296027191014, ...
  11.3812384223577];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Kernel', 'epanechnikov');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.114961423051188, 0.160685607558367, 0.0972793855947719, 0.030683154212933, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.17376333120554, 1.32068649958458, 3.8151363303747, 6.1848636696253, 8.67931350041542, ...
  11.1737633312055];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 2 3 4], 'Kernel', @(z) exp(-abs(z))/2);
asserts.isequal(size(f), [1 5]);
ref = [0.0453623314064461, 0.126892994350865, 0.126799801374684, 0.159055439880563, 0.14682859922933];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 5]);
asserts.isapprox(xi, [0, 1, 2, 3, 4], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Kernel', 'Box');
asserts.isequal(size(f), [1 100]);
ref = [0.0539907587999321, 0.13497689699983, 0.161972276399796, 0.107981517599864, 0.026995379399966, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-0.683789836071081, 1.61269090577582, 3.90917164762272, 6.09082835237728, 8.38730909422418, ...
  10.6837898360711];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Kernel', 'epan');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.114961423051188, 0.160685607558367, 0.0972793855947719, 0.030683154212933, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.17376333120554, 1.32068649958458, 3.8151363303747, 6.1848636696253, 8.67931350041542, ...
  11.1737633312055];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 2], 'Kernel', 'normpdf');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.0490996613776175, 0.105925395117567, 0.130684357909407], 1e-12);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 1, 2], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
%=============================================================================
% bounded support through a log or logit transform
[f, xi, bw] = ksdensity(y, 'Support', 'positive');
asserts.isequal(size(f), [1 100]);
ref = [0.0066674630373382, 0.144465862578172, 0.0279058941042124, 0.00546359257925545, ...
  0.000684164797557653, 6.95271840651503e-05];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.432142993462354, 4.55220293645779, 8.67226287945323, 12.5863198252989, 16.7063797682943, ...
  20.8264397112898];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 10]);
asserts.isequal(size(f), [1 100]);
ref = [0.00650771451588841, 0.126426672886796, 0.153985100228467, 0.116048514186871, 0.0132343572313878, ...
  0.00325290609205353];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.297192686015978, 2.19731685328225, 4.09744102054852, 5.90255897945148, 7.80268314671775, ...
  9.70280731398402];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.429521752063947, 1e-12);
[f, xi, bw] = ksdensity(y, [0.5 1 2 8], 'Support', 'positive', 'Bandwidth', 0.5);
asserts.isequal(size(f), [1 4]);
ref = [0.114607718649732, 0.188696751850489, 0.154031424976428, 0.0403026857975404];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 4]);
asserts.isapprox(xi, [0.5, 1, 2, 8], 1e-12);
asserts.isapprox(bw, 0.5, 1e-12);
[f, xi, bw] = ksdensity([0.5 0.5 0.5], 'Support', 'positive');
asserts.isequal(size(f), [1 100]);
ref = [0.178032109831903, 0.0720280920375897, 0.0108589798382249, 0.00304195086772079, 0.00105846529646137, ...
  0.000441297479762334];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.024893534183932, 2.0487066508324, 4.07251976748086, 5.9951422282969, 8.01895534494537, ...
  10.0427684615938];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 Inf]);
asserts.isequal(size(f), [1 100]);
ref = [0.0066674630373382, 0.144465862578172, 0.0279058941042124, 0.00546359257925545, ...
  0.000684164797557653, 6.95271840651503e-05];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.432142993462354, 4.55220293645779, 8.67226287945323, 12.5863198252989, 16.7063797682943, ...
  20.8264397112898];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
[f, xi, bw] = ksdensity(y, [-1 0 1 5 9.5 10 11], 'Support', 'positive');
asserts.isequal(size(f), [1 7]);
ref = [0, 0, 0.265490160588629, 0.130398059241863, 0.019997622900622, 0.0163918432257444, ...
  0.0109214750316043];
asserts.isapprox(f, ref, 1e-12);
asserts.isequal(size(xi), [1 7]);
asserts.isapprox(xi, [-1, 0, 1, 5, 9.5, 10, 11], 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', 'pos');
asserts.isequal(size(f), [1 100]);
ref = [0.0066674630373382, 0.144465862578172, 0.0279058941042124, 0.00546359257925545, ...
  0.000684164797557653, 6.95271840651503e-05];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.432142993462354, 4.55220293645779, 8.67226287945323, 12.5863198252989, 16.7063797682943, ...
  20.8264397112898];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 10], 'Bandwidth', 0.5);
asserts.isequal(size(f), [1 100]);
ref = [0.00683377286229348, 0.130245652466644, 0.149396952514534, 0.110716727307387, 0.0220298132000054, ...
  0.00341332869440045];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.241924548687968, 2.16437927649081, 4.08683400429365, 5.91316599570635, 7.83562072350919, ...
  9.75807545131203];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.5, 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 2], 'Weights', [1 2 3 4 5 6 7 8 9 10 11], 'Support', 'positive');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0.136800836517781, 0.123012983544676], 1e-12);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 1, 2], 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 10], 'Kernel', 'box');
asserts.isequal(size(f), [1 100]);
ref = [0.256503657115294, 0.102901185247015, 0.151142928529959, 0.100761952353306, 0, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0.501551204415801, 2.31910627333871, 4.13666134226162, 5.86333865773838, 7.68089372666129, ...
  9.4984487955842];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.429521752063947, 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 2], 'Support', 'positive', 'Kernel', @(t) exp(-abs(t))/2);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0, 0.348109552022409, 0.151026333775669], 1e-12);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 1, 2], 1e-12);
asserts.isapprox(bw, 0.279666247374161, 1e-12);
%=============================================================================
% reflection boundary correction
[f, xi, bw] = ksdensity(y, 'Support', 'positive', 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.135442901512846, 0.167573606046224, 0.0362264481034004, 0.0325849217381539, ...
  0.000414443479422107];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0, 2.40735546370569, 4.81471092741139, 7.1016986179318, 9.50905408163749, 11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 10], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.131542218000938, 0.157692013240658, 0.111940238921265, 0.0275280184767118, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0, 2.02020202020202, 4.04040404040404, 5.95959595959596, 7.97979797979798, 10];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, [0 1 5 10 11], 'Support', [0 10], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [1 5]);
asserts.isapprox(f, [0, 0.115249522081216, 0.165211754805434, 0, 0], 1e-12);
asserts.isequal(size(xi), [1 5]);
asserts.isapprox(xi, [0, 1, 5, 10, 11], 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Support', [0 10], 'BoundaryCorrection', 'reflection', 'Kernel', 'box');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.13497689699983, 0.161972276399796, 0.107981517599864, 0.026995379399966, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0, 2.02020202020202, 4.04040404040404, 5.95959595959596, 7.97979797979798, 10];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(-y, 'Support', 'negative', 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [1 100]);
ref = [0.000414443479422107, 0.0325849217381539, 0.0362264481034004, 0.167573606046224, 0.135442901512846, ...
  0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-11.9164095453432, -9.50905408163749, -7.1016986179318, -4.81471092741139, -2.40735546370569, 0];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity([0 y], 'Support', 'nonnegative', 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [1 100]);
ref = [0, 0.1347815065978, 0.11766722771589, 0.0362552615915527, 0.0124819323030716, 0.000257774465513575];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-4.94065645841247e-324, 2.68669588918021, 5.37339177836041, 7.92575287308161, 10.6124487622618, ...
  13.299144651442];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 1.43304821714734, 1e-12);
[f, xi, bw] = ksdensity(y, 'BoundaryCorrection', 'ref', 'Support', [0 10]);
asserts.isequal(size(f), [1 100]);
ref = [0, 0.131542218000938, 0.157692013240658, 0.111940238921265, 0.0275280184767118, 0];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [0, 2.02020202020202, 4.04040404040404, 5.95959595959596, 7.97979797979798, 10];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
%=============================================================================
% Bandwidth given, its Width alias and an abbreviated name
[f, xi, bw] = ksdensity(y, 'Bandwidth', 'normal-approx');
asserts.isequal(size(f), [1 100]);
ref = [0.000840249918293194, 0.100317770825515, 0.150362710680748, 0.0825029635569022, 0.0372437891777704, ...
  0.000414443479422107];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640954534318, 0.878099361866183, 3.67260826907555, 6.32739173092445, 9.12190063813382, ...
  11.9164095453432];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 0.972136515114395, 1e-12);
[f, xi, bw] = ksdensity(y, 'Width', 2);
asserts.isequal(size(f), [1 100]);
ref = [0.000455663253492627, 0.0351407789602227, 0.130138836165796, 0.0741012530927574, 0.0127573462490946, ...
  0.000202382383917288];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-5, -0.959595959595959, 3.08080808080808, 6.91919191919192, 10.959595959596, 15];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 2, 1e-12);
[f, xi, bw] = ksdensity(y, 'band', 2);
asserts.isequal(size(f), [1 100]);
ref = [0.000455663253492627, 0.0351407789602227, 0.130138836165796, 0.0741012530927574, 0.0127573462490946, ...
  0.000202382383917288];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-12);
asserts.isequal(size(xi), [1 100]);
ref = [-5, -0.959595959595959, 3.08080808080808, 6.91919191919192, 10.959595959596, 15];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-12);
asserts.isapprox(bw, 2, 1e-12);
[f, xi, bw] = ksdensity(y, 'Bandwidth', Inf);
asserts.isequal(size(f), [1 100]);
asserts.isapprox(f([1 21 41 60 80 100]), [0, 0, 0, 0, 0, 0], 1e-12);
asserts.isequal(size(xi), [1 100]);
asserts.isapprox(xi([1 21 41 60 80 100]), [-Inf, -Inf, -Inf, Inf, Inf, Inf], 1e-12);
asserts.isapprox(bw, Inf, 1e-12);
%=============================================================================
% single data give single results
[f, xi, bw] = ksdensity(single(y));
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [1 100]);
ref = [0.000840249820612371, 0.100317746400833, 0.150362700223923, 0.0825029760599136, 0.0372437871992588, ...
  0.000414443638874218];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-6);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [1 100]);
ref = [-1.91640973091125, 0.878098964691162, 3.67260766029358, 6.32739162445068, 9.12190055847168, ...
  11.9164094924927];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-6);
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, 0.972136557102203, 1e-6);
[f, xi, bw] = ksdensity(single(y), [0 2 4]);
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.0490996614098549, 0.130684360861778, 0.156831622123718], 1e-6);
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 2, 4], 1e-6);
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, 0.972136557102203, 1e-6);
[f, xi, bw] = ksdensity(y, single([0 2 4]));
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [1 3]);
asserts.isapprox(f, [0.0490996651351452, 0.130684375762939, 0.156831637024879], 1e-6);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [1 3]);
asserts.isapprox(xi, [0, 2, 4], 1e-6);
asserts.isapprox(bw, 0.972136515114395, 1e-6);
[f, xi, bw] = ksdensity(single(y), 'Support', 'positive');
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [1 100]);
ref = [0.00666746217757463, 0.144465819001198, 0.0279058683663607, 0.00546358851715922, ...
  0.000684163591358811, 6.95271010044962e-05];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-6);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [1 100]);
ref = [0.432143002748489, 4.55220413208008, 8.67226505279541, 12.5863218307495, 16.7063827514648, ...
  20.8264427185059];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-6);
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, 0.279666244983673, 1e-6);
[f, xi, bw] = ksdensity(y, 'Bandwidth', single(1));
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [1 100]);
ref = [0.000818227883428335, 0.0968453735113144, 0.150443881750107, 0.0819863379001617, 0.0359920151531696, ...
  0.000402895879233256];
asserts.isapprox(f([1 21 41 60 80 100]), ref, 1e-6);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [1 100]);
ref = [-2, 0.828282833099365, 3.65656566619873, 6.34343433380127, 9.17171764373779, 12];
asserts.isapprox(xi([1 21 41 60 80 100]), ref, 1e-6);
asserts.isequal(class(bw), 'single');
asserts.isapprox(bw, 1, 1e-6);
%=============================================================================
% errors
asserts.checkerror('ksdensity()', _('Not enough input arguments.'));
msg = _('X must be a nonempty real vector or two-column matrix of class double or single.');
asserts.checkerror('ksdensity(int32([1 2]))', msg);
asserts.checkerror('ksdensity(true(1, 3))', msg);
asserts.checkerror('ksdensity([])', msg);
asserts.checkerror('ksdensity(magic(3))', msg);
asserts.checkerror('ksdensity(zeros(0, 2))', msg);
asserts.checkerror('ksdensity({1})', msg);
asserts.checkerror('ksdensity([NaN NaN])', _('X must contain at least one valid observation.'));
asserts.checkerror('ksdensity([1 2], [1 2], ''Weights'', [1 2 3])', sprintf(_('%s must match X.'), 'Weights'));
asserts.checkerror('ksdensity([1 2], ''Censoring'', [0 1 0])', sprintf(_('%s must match X.'), 'Censoring'));
asserts.checkerror('ksdensity([1 2], ''Censoring'', [0 2])', _('Censoring must contain only 0 and 1 values.'));
asserts.checkerror('ksdensity([1 2], ''Censoring'', [1 1])', ...
  _('Cannot estimate the density when all observations are censored.'));
msg = sprintf(_('%s must be a positive scalar.'), 'Bandwidth');
asserts.checkerror('ksdensity([1 2], [1 2], ''Bandwidth'', 0)', msg);
asserts.checkerror('ksdensity([1 2], [1 2], ''Bandwidth'', -1)', msg);
asserts.checkerror('ksdensity([1 2], [1 2], ''Bandwidth'', NaN)', msg);
asserts.checkerror('ksdensity([1 2], [1 2], ''Bandwidth'', [1 2])', msg);
asserts.checkerror('ksdensity([1 2], ''Bandwidth'', ''plugin'')', sprintf(_('Unsupported %s.'), 'bandwidth method'));
asserts.checkerror('ksdensity([1 2], ''Function'', ''bad'')', sprintf(_('Unsupported %s.'), 'function type'));
asserts.checkerror('ksdensity([1 2], ''Kernel'', 3)', _('Kernel must be a kernel name or a function handle.'));
asserts.checkerror('ksdensity([1 2], ''Support'', [2 1])', _('Support must be a two-element increasing vector.'));
asserts.checkerror('ksdensity([1 2], ''Support'', [0 10 20])', _('Support must be a two-element increasing vector.'));
asserts.checkerror('ksdensity([1 2], ''Support'', ''bad'')', sprintf(_('Unsupported %s.'), 'support'));
msg = _('X values must be strictly inside the support.');
asserts.checkerror('ksdensity(y, ''Support'', [1 10])', msg);
asserts.checkerror('ksdensity([0 1 2], ''Support'', ''positive'')', msg);
asserts.checkerror('ksdensity(y, ''Support'', ''negative'', ''BoundaryCorrection'', ''reflection'')', msg);
msg = _('BoundaryCorrection must be ''reflection'' when Support is ''nonnegative'' or ''negative''.');
asserts.checkerror('ksdensity(y, ''Support'', ''nonnegative'')', msg);
asserts.checkerror('ksdensity(-y, ''Support'', ''negative'')', msg);
asserts.checkerror('ksdensity(y, ''BoundaryCorrection'', ''bad'')', ...
  sprintf(_('Unsupported %s.'), 'boundary correction'));
asserts.checkerror('ksdensity(y, ''NumPoints'', ''a'')', _('NumPoints must be a numeric scalar.'));
asserts.checkerror('ksdensity(y, [1 2; 3 4])', sprintf(_('%s must be a real numeric vector.'), 'Points'));
asserts.checkerror('ksdensity(y, ''Function'', ''icdf'', ''Kernel'', @(t) exp(-abs(t)) / 2)', ...
  _('Inverse cdf is not available for a custom kernel.'));
asserts.checkerror('ksdensity(y, ''Frequency'', 1:11)', _('Unknown option.'));
asserts.checkerror('ksdensity(y, ''PlotFcn'', ''surf'')', _('Unknown option.'));
asserts.checkerror('ksdensity(y, ''Bandwidth'')', _('Name-value argument must be followed by a value.'));
%=============================================================================
