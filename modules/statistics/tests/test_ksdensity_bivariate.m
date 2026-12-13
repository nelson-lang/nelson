%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
T = [1 2; 2 3; 3 3; 4 6; 5 5; 2.5 1; 3.5 4];
Q = [2 3; 3 4; 1 1; 4.5 5.5];
k = (1:40)';
D = [2 * mod(k * 0.618034, 1) + k / 20, mod(k * 0.414214 + 0.1, 1) - mod(k * 0.732051, 1)];
%=============================================================================
% two-column data: 30-by-30 grid and one normal-approx bandwidth per column
[f, xi, bw] = ksdensity(T);
asserts.isequal(size(f), [900 1]);
asserts.isequal(size(xi), [900 2]);
asserts.isapprox([f(1) f(31) f(450) f(900) max(f) sum(f)], [1.1007547187595082e-07 3.061700459760222e-07 ...
  0.00012116078150392657 1.9246609369768046e-07 0.05251237213359783 7.049481799985789], 1e-12);
asserts.isapprox([xi(1, :) xi(2, :) xi(31, :) xi(900, :)], [-2.215804416899112 -2.215804416899112 -2.215804416899112 ...
  -1.8216110088371043 -1.856093767457794 -2.215804416899112 8.215804416899111 9.215804416899111], 1e-14);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
% the first column varies slowest
asserts.isequal(xi(1:30, 1), repmat(xi(1, 1), 30, 1));
asserts.isequal(unique(xi(:, 2)), xi(1:30, 2));
[f, xi, bw] = ksdensity([1 2; 3 4]);
asserts.isapprox([f(1) f(2) f(465) max(f)], [5.629269085729974e-06 1.1843120842712008e-05 0.050570789193890756 ...
  0.05209732899250393], 1e-12);
asserts.isapprox(bw, [1.320828344166552 1.320828344166552], 1e-14);
%=============================================================================
% evaluation points, cdf and survivor
[f, xi, bw] = ksdensity(T, Q);
asserts.isapprox(f, [0.04894259690815329; 0.04429593675693433; 0.023120240944780376; 0.037223800740851014], 1e-12);
asserts.isequal(xi, Q);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Function', 'cdf');
asserts.isapprox(f, [0.19178127321220867; 0.4114282920758945; 0.01922571839649736; 0.7216822391704462], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Function', 'survivor');
asserts.isapprox(f, [0.8082187267877914; 0.5885717079241055; 0.9807742816035027; 0.27831776082955384], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
asserts.isapprox(ksdensity(T, Q, 'Function', 'survivor'), 1 - ksdensity(T, Q, 'Function', 'cdf'), 1e-14);
%=============================================================================
% bandwidth: scalar, row and column forms
[f, xi, bw] = ksdensity(T, Q, 'Bandwidth', [0.5 1]);
asserts.isapprox(f, [0.05939875999360737; 0.060044556914555784; 0.028920760291170407; 0.05069985586583066], 1e-12);
asserts.isapprox(bw, [0.5 1], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Bandwidth', 0.8);
asserts.isapprox(f, [0.06332818959015495; 0.054457683421870934; 0.02317366772020753; 0.05092857557185993], 1e-12);
asserts.isapprox(bw, [0.8 0.8], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Bandwidth', [0.5; 1]);
asserts.isapprox(f, [0.05939875999360737; 0.060044556914555784; 0.028920760291170407; 0.05069985586583066], 1e-12);
asserts.isapprox(bw, [0.5; 1], 1e-14);
asserts.isequal(size(bw), [2 1]);
[f, xi] = ksdensity(T, [], 'Bandwidth', 1);
asserts.isapprox(f(1:3), [9.487913859492275e-08; 3.890871438670915e-07; 1.3959326953362504e-06], 1e-12);
asserts.isapprox(xi([1 900], :), [-2 -2; 8 9], 1e-14);
% a column bandwidth gives the grid of the second column from the first column limits
[f, xi, bw] = ksdensity(T, 'Bandwidth', [0.5; 1]);
asserts.isapprox([f(1) f(2) max(f)], [1.6946983179019075e-07 6.342990518776103e-07 0.0735594640726022], 1e-12);
asserts.isapprox([xi(1, :) xi(900, :)], [-0.5 -2 6.5 8], 1e-14);
% a zero spread uses the range, and a constant column gives a unit bandwidth
[f, xi, bw] = ksdensity([1 2; 1.5 3; 1 5], [1 1; 1 3]);
asserts.isapprox(f, [0.08839979043078003; 0.1523186349991782], 1e-12);
asserts.isapprox(bw, [0.41634158882780214 1.2345191662796209], 1e-14);
[f, xi, bw] = ksdensity([1 2; 1 3; 1 5], [1 1; 1 3]);
asserts.isapprox(f, [0.03937500748911861; 0.09240885834126597], 1e-12);
asserts.isapprox(bw, [1 1], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Bandwidth', [1 Inf], 'Function', 'cdf');
asserts.isapprox(f, [0.13567462642676104; 0.25000000000000006; 0.053985987267695275; 0.4103817941747639], 1e-12);
asserts.isapprox(bw, [1 Inf], 1e-14);
%=============================================================================
% kernels: product of one-dimensional kernels
[f, xi, bw] = ksdensity(T, Q, 'Kernel', 'box');
asserts.isapprox(f, [0.041442310468337844; 0.03108173285125338; 0.020721155234168922; 0.03108173285125338], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Kernel', 'triangle');
asserts.isapprox(f, [0.05099173724446709; 0.044839204093229536; 0.025946958188493352; 0.033134740618069654], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Kernel', 'epanechnikov');
asserts.isapprox(f, [0.046172492581561246; 0.04278102621949205; 0.02486127723034175; 0.032620079122129296], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Kernel', @(z) exp(-abs(z)) / 2);
asserts.isapprox(f, [0.054740996423001995; 0.04225078224078992; 0.022754276311635242; 0.028628475144552655], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Kernel', 'epanechnikov', 'Function', 'cdf');
asserts.isapprox(f, [0.19174499329479266; 0.4036542343157105; 0.02185019170268868; 0.7232574506296908], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
% a custom kernel is used as given for the cdf
[f, xi, bw] = ksdensity(T, Q, 'Kernel', @(z) exp(-abs(z)) / 2, 'Function', 'cdf');
asserts.isapprox(f, [0.06289982594895602; 0.04854801744230265; 0.02614566984745106; 0.03289538410776381], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'width', 0.6, 'kern', 'tri', 'Func', 'surv');
asserts.isapprox(f, [0.8009043040144862; 0.533413283516977; 0.9963523097113064; 0.24435650083086924], 1e-12);
asserts.isapprox(bw, [0.6 0.6], 1e-14);
%=============================================================================
% bounded support: log, logit and reflection per column
[f, xi, bw] = ksdensity(T, Q, 'Support', 'positive');
asserts.isapprox(f, [0.04772098639355937; 0.03775893214182503; 0.050180659323590684; 0.017491048007580837], 1e-12);
asserts.isapprox(bw, [0.3083764264177093 0.43463216185090353], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Support', [0 0; 10 10]);
asserts.isapprox(f, [0.048068659471270474; 0.04019403260597157; 0.04693224241249099; 0.029716703023571864], 1e-12);
asserts.isapprox(bw, [0.4736159054365419 0.5777691092497799], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Support', [0 0; 10 10], 'Function', 'cdf');
asserts.isapprox(f, [0.19768184271486874; 0.41464217521915336; 0.006521084776240788; 0.7080254438152686], 1e-12);
asserts.isapprox(bw, [0.4736159054365419 0.5777691092497799], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Support', [0 0; 10 10], 'BoundaryCorrection', 'reflection');
asserts.isapprox(f, [0.04923433286150102; 0.044299803236110075; 0.027334633632784443; 0.03722380097433608], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Support', [0 0; 10 10], 'BoundaryCorrection', 'reflection', 'Function', 'cdf');
asserts.isapprox(f, [0.1914657454739785; 0.4114147659578546; 0.017866288311961603; 0.7216822183944538], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Support', [0 -Inf; Inf Inf]);
asserts.isapprox(f, [0.059719590580225176; 0.04807964949412028; 0.0463322307082922; 0.030252785930552535], 1e-12);
asserts.isapprox(bw, [0.3083764264177093 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity([T(:, 1) T(:, 2) - 1], Q, 'Support', 'nonnegative', 'BoundaryCorrection', 'reflection');
asserts.isapprox(f, [0.03243841602196634; 0.029064998278263282; 0.04844805974204274; 0.023471481426907137], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(-T, -Q, 'Support', 'negative', 'BoundaryCorrection', 'reflection');
asserts.isapprox(f, [0.04923433286150102; 0.044299803236110075; 0.027334633632784443; 0.03722380097433568], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Kernel', 'box', 'Function', 'survivor', 'Support', 'positive', 'Weights', 7:-1:1);
asserts.isapprox(f, [0.7225556301670483; 0.5052691600620275; 0.9950470401195246; 0.2619366832182155], 1e-12);
asserts.isapprox(bw, [0.3083764264177093 0.43463216185090353], 1e-14);
[f, xi, bw] = ksdensity(T, 'Support', 'positive', 'Function', 'cdf');
asserts.isapprox([f(1) f(2) f(31) f(450) f(900)], [0 1.1921245052175327e-05 2.7958956104907378e-08 ...
  0.9516539073563338 0.9995472498688744], 1e-12);
asserts.isapprox([xi(1, :) xi(900, :)], [0.39648015910279 0.2714719430258632 12.610971533391957 ...
  22.101731520109162], 1e-14);
asserts.isapprox(bw, [0.3083764264177093 0.43463216185090353], 1e-14);
[f, xi] = ksdensity(T, 'Support', [0 0; 10 10], 'BoundaryCorrection', 'reflection', 'Function', 'cdf');
asserts.isapprox([f(1) f(30) f(31) f(450) f(900)], [0 0 0 0.7167018627830221 0.9996019760409663], 1e-12);
asserts.isapprox([xi(1, :) xi(900, :)], [0 0 8.215804416899111 9.215804416899111], 1e-14);
%=============================================================================
% points outside the support or not finite
P = [Q; NaN NaN; Inf 1; 1 -Inf; -1 2; 11 4; -1 11];
[f, xi, bw] = ksdensity(T, P);
asserts.isapprox(f, [0.04894259690815329; 0.04429593675693433; 0.023120240944780376; 0.037223800740851014; 0; 0; 0; ...
  0.0038007271086586045; 2.0165579065716216e-09; 7.038798866280097e-12], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, P, 'Function', 'cdf');
asserts.isapprox(f, [0.19178127321220867; 0.4114282920758945; 0.01922571839649736; 0.7216822391704462; 1; 1; 0; ...
  0.0023479656178906697; 0.6174280940310343; 0.00489193723571761], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
% the cdf is 0 below a lower bound and 1 beyond an upper bound, the upper bound first
[f, xi, bw] = ksdensity(T, [Q; -1 2; 11 4; -1 11; 0 3], 'Support', [0 0; 10 10], 'Function', 'cdf');
asserts.isapprox(f, [0.19768184271486874; 0.41464217521915336; 0.006521084776240788; 0.7080254438152686; 0; 1; 1; ...
  0], 1e-12);
asserts.isapprox(bw, [0.4736159054365419 0.5777691092497799], 1e-14);
%=============================================================================
% weights and missing data
[f, xi, bw] = ksdensity(T, Q, 'Weights', 1:7);
asserts.isapprox(f, [0.03481376679326892; 0.050543109561565734; 0.015976633656963165; 0.0446457879400466], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
asserts.isequal(ksdensity(T, Q, 'Weights', (1:7)'), f);
[f, xi, bw] = ksdensity(T, Q, 'Weights', [1 NaN 1 1 1 1 1]);
asserts.isapprox(f, [0.02822133105740502; 0.041382575583305804; 0.020484415607586; 0.038377665154405376], 1e-12);
asserts.isapprox(bw, [0.824873657068646 1.649747314137292], 1e-14);
[f, xi, bw] = ksdensity([T; NaN 1; 2 NaN], Q);
asserts.isapprox(f, [0.048942596908153266; 0.04429593675693431; 0.023120240944780365; 0.03722380074085099], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity([T; Inf 1], Q);
asserts.isapprox(f, [0.03472559853496031; 0.03450881451904134; 0.01859134156183416; 0.0267976219271589], 1e-12);
asserts.isapprox(bw, [1.0483421514996998 1.5725132272495497], 1e-14);
% negative weights may give a negative estimate, which is set to zero
[f, xi, bw] = ksdensity(T, Q, 'Weights', [1 1 1 1 1 1 -10]);
asserts.isapprox(f, [0.006954219450381866; 0.2641238249871837; 0; 0.027462112743160853], 1e-12);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Weights', [1 1 1 1 1 1 -6]);
asserts.isequal(f, zeros(4, 1));
%=============================================================================
% larger data: kernels far from a point are skipped beyond four bandwidths
[f, xi, bw] = ksdensity(D);
asserts.isapprox([f(1) f(2) f(40) f(400) f(899) max(f) sum(f)], [1.6560073988656676e-07 8.522977880920524e-07 ...
  0.0014540699341500235 0.21059961358209062 0 0.32606595894369683 47.35553217852703], 1e-12);
asserts.isapprox([xi(1, :) xi(900, :)], [-0.9456921389377944 -1.422562163321364 4.960548138937793 ...
  1.5836591633213652], 1e-14);
asserts.isapprox(bw, [0.4586773796459312 0.2361727211071216], 1e-14);
[f, xi, bw] = ksdensity(D, 'Function', 'cdf');
asserts.isapprox([f(1) f(2) f(40) f(400) f(870) f(899) f(900)], [1.3072039523603551e-09 7.471652203583731e-09 ...
  6.680786098098032e-05 0.06805353517282504 0.9997338650600471 0.9997282236868428 0.9998958467497943], 1e-12);
asserts.isapprox(bw, [0.4586773796459312 0.2361727211071216], 1e-14);
[f, xi, bw] = ksdensity(D, 'Support', [-1 -2; 6 2], 'BoundaryCorrection', 'reflection');
asserts.isapprox([f(1) f(2) f(40) f(400) f(899) max(f)], [2.4473422466440975e-07 1.2595743140687176e-06 ...
  0.0014967542537394221 0.21059961358209062 0 0.32606595894369683], 1e-12);
asserts.isapprox([xi(1, :) xi(900, :)], [-0.9456921389377944 -1.422562163321364 4.960548138937793 ...
  1.5836591633213652], 1e-14);
[f, xi, bw] = ksdensity(D(1:33, :));
asserts.isapprox([f(1) f(2) f(40) f(400) f(899) max(f)], [1.717046565140462e-07 9.359736256791577e-07 ...
  0.001672718807924431 0.1928034612649862 2.5846624450827434e-09 0.3740882466334686], 1e-12);
[f, xi, bw] = ksdensity(D, 'Kernel', @(z) exp(-abs(z)) / 2);
asserts.isapprox([f(1) f(2) f(40) f(400) f(899) max(f)], [0.00012018414864788634 0.00018641084312876158 ...
  0.006926423052945597 0.18277030565265956 7.780461981501514e-05 0.31793687875792076], 1e-12);
[f, xi, bw] = ksdensity(D, 'Support', [-1 -2; 6 2]);
asserts.isapprox([f(1) f(2) f(40) f(400) f(899) max(f)], [0 4.183049439642921e-06 0.009179385954291911 ...
  0.24491890501168223 0 0.3195213158667027], 1e-12);
asserts.isapprox([xi(1, :) xi(900, :)], [-0.2823218106179404 -1.2466882636523784 4.670890150860346 ...
  1.3568704827552371], 1e-14);
asserts.isapprox(bw, [0.27001726976491386 0.237991420823387], 1e-14);
%=============================================================================
% single precision
[f, xi, bw] = ksdensity(single(T), Q);
asserts.isequal({class(f), class(xi), class(bw)}, {'double', 'double', 'single'});
asserts.isapprox(f, [0.04894259572029114; 0.044295936822891235; 0.02312024123966694; 0.037223801016807556], 1e-6);
asserts.isapprox(bw, [1.0719348192214966 1.0719348192214966], 1e-7);
[f, xi, bw] = ksdensity(T, single(Q));
asserts.isequal({class(f), class(xi), class(bw)}, {'single', 'single', 'double'});
asserts.isapprox(f, [0.048942599445581436; 0.044295940548181534; 0.023120243102312088; 0.037223801016807556], 1e-6);
asserts.isapprox(bw, [1.0719348056330373 1.0719348056330373], 1e-14);
[f, xi, bw] = ksdensity(T, Q, 'Bandwidth', single([0.5 1]));
asserts.isequal({class(f), class(xi), class(bw)}, {'double', 'double', 'single'});
asserts.isapprox(f, [0.05939876660704613; 0.06004456430673599; 0.028920762240886688; 0.050699859857559204], 1e-6);
asserts.isapprox(bw, [0.5 1], 0);
[f, xi, bw] = ksdensity(single(T));
asserts.isequal({class(f), class(xi), class(bw)}, {'single', 'single', 'single'});
asserts.isapprox(f(1:3), [1.100754900562606e-07; 4.2116957388316223e-07; 1.4218139767763205e-06], 1e-5);
asserts.isapprox(xi(1:2, :), [-2.2158045768737793 -2.2158045768737793; -2.2158045768737793 -1.8216111660003662], 1e-6);
asserts.isapprox(bw, [1.0719348192214966 1.0719348192214966], 1e-7);
%=============================================================================
% errors
msg = _('X must be a nonempty real vector or two-column matrix of class double or single.');
asserts.checkerror('ksdensity(ones(4, 3))', msg);
asserts.checkerror('ksdensity(zeros(0, 2))', msg);
asserts.checkerror('ksdensity(true(4, 2))', msg);
asserts.checkerror('ksdensity(int32(T))', msg);
asserts.checkerror('ksdensity([NaN NaN; NaN 1])', _('X must contain at least one valid observation.'));
msg = _('Points must be a nonempty real two-column matrix.');
asserts.checkerror('ksdensity(T, [2 3 4])', msg);
asserts.checkerror('ksdensity(T, {1})', msg);
asserts.checkerror('ksdensity(T(:, 1), Q)', sprintf(_('%s must be a real numeric vector.'), 'Points'));
msg = _('Bandwidth must be a positive scalar or a two-element vector.');
asserts.checkerror('ksdensity(T, ''Bandwidth'', [1 2 3])', msg);
asserts.checkerror('ksdensity(T, ''Bandwidth'', [1 2; 3 4])', msg);
asserts.checkerror('ksdensity(T, ''Bandwidth'', 0)', msg);
asserts.checkerror('ksdensity(T, ''Bandwidth'', [1 -1])', msg);
asserts.checkerror('ksdensity(T, ''Bandwidth'', [1 NaN])', msg);
asserts.checkerror('ksdensity(T, ''Bandwidth'', [1 2i])', msg);
asserts.checkerror('ksdensity(T, ''Bandwidth'', ''plug-in'')', ...
  _('The plug-in bandwidth is not supported for two-column data.'));
asserts.checkerror('ksdensity(T, ''Bandwidth'', ''foo'')', sprintf(_('Unsupported %s.'), 'bandwidth method'));
msg = _('Function must be ''pdf'', ''cdf'' or ''survivor'' for two-column data.');
asserts.checkerror('ksdensity(T, ''Function'', ''icdf'')', msg);
asserts.checkerror('ksdensity(T, ''Function'', ''cumhazard'')', msg);
asserts.checkerror('ksdensity(T, ''NumPoints'', 10)', _('Unknown option.'));
asserts.checkerror('ksdensity(T, ''Censoring'', zeros(7, 1))', _('Unknown option.'));
msg = _('Support must be a 2-by-2 matrix of lower and upper bounds.');
asserts.checkerror('ksdensity(T, ''Support'', [0 10])', msg);
asserts.checkerror('ksdensity(T, ''Support'', [0 0 0 0])', msg);
asserts.checkerror('ksdensity(T, ''Support'', [0 10; 0 10])', ...
  _('Each lower bound of the support must be less than its upper bound.'));
asserts.checkerror('ksdensity(T, ''Support'', ''foo'')', sprintf(_('Unsupported %s.'), 'support'));
msg = _('X values must be strictly inside the support.');
asserts.checkerror('ksdensity(T, ''Support'', [0 0; 4 10])', msg);
asserts.checkerror('ksdensity(T, ''Support'', [1 0; 10 10])', msg);
asserts.checkerror('ksdensity(T, ''Support'', ''negative'', ''BoundaryCorrection'', ''reflection'')', msg);
asserts.checkerror('ksdensity(T, ''Support'', ''nonnegative'')', ...
  _('BoundaryCorrection must be ''reflection'' when Support is ''nonnegative'' or ''negative''.'));
msg = sprintf(_('%s must match X.'), 'Weights');
asserts.checkerror('ksdensity(T, ''Weights'', 1:6)', msg);
asserts.checkerror('ksdensity(T, ''Weights'', ones(7, 2))', msg);
asserts.checkerror('ksdensity(T, ''Kernel'', 3)', _('Kernel must be a kernel name or a function handle.'));
msg = sprintf(_('Unsupported %s.'), 'plot function');
asserts.checkerror('ksdensity(T, ''PlotFcn'', ''mesh'')', msg);
asserts.checkerror('ksdensity(T, ''PlotFcn'', ''sur'')', msg);
asserts.checkerror('ksdensity(T(:, 1), ''PlotFcn'', ''surf'')', _('Unknown option.'));
%=============================================================================
% plots: a call without outputs draws a 100-by-100 surface interpolated from the estimate
f = figure('Visible', 'off');
ans = 7;
ksdensity(T)
asserts.isequal(ans, 7);
h = gca().Children;
asserts.isequal(numel(h), 1);
asserts.isequal(h.Type, 'surface');
asserts.isequal(size(h.ZData), [100 100]);
asserts.isapprox(h.XData(1, [1 100]), [-2.215804416899112 8.215804416899111], 1e-14);
asserts.isapprox(h.YData([1 100], 1), [-2.215804416899112; 9.215804416899111], 1e-14);
asserts.isapprox(h.ZData(1:2, 1:2), [1.1007547187595082e-07 1.6751731681435557e-07; ...
  2.012041373416491e-07 2.5864598228005385e-07], 1e-10);
asserts.isapprox(h.ZData(50, 50), 0.0492921602172861, 1e-12);
asserts.isequal(gca().View, [-37.5 30]);
clf(f);
txt = evalc('ksdensity(T)');
asserts.isequal(txt, '');
asserts.isequal(numel(gca().Children), 1);
clf(f);
ksdensity(T, 'Function', 'survivor');
h = gca().Children;
asserts.isapprox(h.ZData(1:2, 1:2), [0.99999999190738453 0.99999998750647101; ...
  0.99999998400694123 0.99999997960602782], 1e-12);
asserts.isapprox(h.ZData(50, 50), 0.64798042901527619, 1e-12);
%=============================================================================
% plots: PlotFcn
clf(f);
ksdensity(T, 'PlotFcn', 'contour');
h = gca().Children;
asserts.isequal(numel(h), 1);
asserts.isequal(h.Type, 'contour');
asserts.isequal(gca().View, [0 90]);
clf(f);
ksdensity(T, 'PlotFcn', 'surfc');
asserts.isequal(numel(gca().Children), 2);
clf(f);
ksdensity(T, 'PlotFcn', 'plot3');
h = gca().Children;
asserts.isequal(h.Type, 'line');
asserts.isequal(h.Marker, 'x');
asserts.isequal(h.LineStyle, 'none');
asserts.isequal(numel(h.XData), 900);
%=============================================================================
% plots: given points, on a grid or scattered
[gx, gy] = meshgrid(1:3, 2:5);
clf(f);
ksdensity(T, [gx(:) gy(:)]);
h = gca().Children;
asserts.isequal(h.Type, 'surface');
asserts.isequal(h.XData(1, [1 100]), [1 3]);
asserts.isequal(h.YData([1 100], 1), [2; 5]);
asserts.isapprox(h.ZData(1:2, 1:2), [0.035361189463596523 0.03559025231280239; ...
  0.035236349599574335 0.0354654124487802], 1e-12);
asserts.isapprox(h.ZData(50, 50), 0.04055707750168153, 1e-12);
clf(f);
ksdensity(T, [2 3; 3 4; 5 5]);
h = gca().Children;
asserts.isequal(h.Type, 'surface');
asserts.isequal(size(h.ZData), [100 100]);
asserts.isapprox(h.ZData([1 end]), [0.048942596908153287 0.03356496023015301], 1e-12);
asserts.istrue(isnan(h.ZData(100, 1)));
% too few points, points on a line or single data: markers only
clf(f);
ksdensity(T, [2 3; 3 4]);
h = gca().Children;
asserts.isequal(h.Type, 'line');
asserts.isequal(h.Marker, 'x');
asserts.isapprox(h.ZData, [0.048942596908153287 0.044295936756934329], 1e-14);
clf(f);
ksdensity(T, [2 3; 3 4; 4 5]);
asserts.isequal(gca().Children.Type, 'line');
clf(f);
ksdensity(single(T), 'PlotFcn', 'contour');
asserts.isequal(gca().Children.Type, 'line');
%=============================================================================
% plots: axes as first argument, held axes and outputs
clf(f);
ax1 = subplot(1, 2, 1);
ax2 = subplot(1, 2, 2);
ksdensity(ax1, T);
asserts.isequal(numel(ax1.Children), 1);
asserts.isequal(numel(ax2.Children), 0);
asserts.isequal(gca(), ax2);
[d, xi] = ksdensity(ax1, T, Q);
asserts.isequal(numel(ax1.Children), 1);
asserts.isapprox(d, [0.04894259690815329; 0.04429593675693433; 0.023120240944780376; 0.037223800740851014], 1e-12);
clf(f);
ax = axes(f);
hold(ax, 'on');
plot(ax, 1, 1);
ksdensity(ax, T);
asserts.isequal(numel(ax.Children), 2);
asserts.isequal(ax.View, [0 90]);
clf(f);
[d, xi, bw] = ksdensity(T);
asserts.isequal(numel(f.Children), 0);
close(f);
%=============================================================================
