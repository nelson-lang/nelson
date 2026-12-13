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
%=============================================================================
% innermost intervals and their masses, an exact value x being the interval (x - eps(x), x]
[F, X] = ecdf([1 2; 3 4; 2 2; 5 Inf; -Inf 3]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.6; 0.8; 1], 1e-12);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [-Inf; 2; 3; 5; 2; 2; 4; Inf], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 3; 2; 2; 4], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2], 'Function', 'survivor');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [1; 0.333333333333333; 0], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 3; 2; 2; 4], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2; 5 Inf; -Inf 3], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.916290731874155; 1.6094379124341; Inf], 1e-12);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [-Inf; 2; 3; 5; 2; 2; 4; Inf], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2; 5 Inf; -Inf 3], 'Frequency', [1 2 1 1 1]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.5; 0.833333333333333; 1], 1e-12);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [-Inf; 2; 3; 5; 2; 2; 4; Inf], 1e-12);
[F, X] = ecdf([1 1; 2 2; 3 3]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.333333333333333; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [1; 1; 2; 3; 1; 1; 2; 3], 1e-12);
[F, X] = ecdf([0 1; 0.5 2; 1 3; 2 4; 2.5 Inf]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.4; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [0; 0.5; 2.5; 0.5; 1; 3], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2], 'Censoring', [0 1 0]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 3; 2; 2; 4], 1e-12);
[F, X] = ecdf([1 2; 1 2; 3 4]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 1; 3; 1; 2; 4], 1e-12);
[F, X] = ecdf([0 1; 0.5 2; 1 3; 2 4; 2.5 Inf], 'Function', 'survivor');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [1; 0.6; 0], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [0; 0.5; 2.5; 0.5; 1; 3], 1e-12);
[F, X] = ecdf([1 1; 2 Inf; 3 3; 4 Inf; 5 5]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.2; 0.466666659330701; 1], 1e-12);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [1; 1; 3; 5; 1; 1; 3; 5], 1e-12);
[F, X] = ecdf([1 NaN; 2 3; 4 5]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [2; 2; 4; 2; 3; 5], 1e-12);
[F, X] = ecdf([NaN NaN; 2 3; 4 5]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [2; 2; 4; 2; 3; 5], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 1.09861228866811; Inf], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 3; 2; 2; 4], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2], 'Bounds', 'on');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 3; 2; 2; 4], 1e-12);
[F, X] = ecdf([0 1; 1 2; 2 3; 3 4]);
asserts.isequal(size(F), [5 1]);
asserts.isapprox(F, [0; 0.25; 0.5; 0.75; 1], 1e-12);
asserts.isequal(size(X), [5 2]);
asserts.isapprox(X(:), [0; 0; 1; 2; 3; 0; 1; 2; 3; 4], 1e-12);
[F, X] = ecdf([1 2; 1 2]);
asserts.isequal(size(F), [2 1]);
asserts.isapprox(F, [0; 1], 1e-12);
asserts.isequal(size(X), [2 2]);
asserts.isapprox(X(:), [1; 1; 1; 2], 1e-12);
[F, X] = ecdf([-Inf 1; 2 Inf]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [-Inf; -Inf; 2; -Inf; 1; Inf], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 3; 2; 2; 4], 1e-12);
[F, X] = ecdf([0 0; 1 2]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
ref = [-4.94065645841247e-324; -4.94065645841247e-324; 1; -4.94065645841247e-324; 0; 2];
asserts.isapprox(X(:), ref, 1e-12);
[F, X] = ecdf([-2 -2; 1 2]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [-2; -2; 1; -2; -2; 2], 1e-12);
[F, X] = ecdf([2 2; 2 3]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [2; 2; 2; 2; 2; 3], 1e-12);
[F, X] = ecdf([1 2; 2 2; 2 3]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 2; 2; 2; 2; 3], 1e-12);
[F, X] = ecdf([1 2; 2 3]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 1; 2; 1; 2; 3], 1e-12);
[F, X] = ecdf([1 2; 3 4; 2 2], 'Frequency', [1 0 1]);
asserts.isequal(size(F), [2 1]);
asserts.isapprox(F, [0; 1], 1e-12);
asserts.isequal(size(X), [2 2]);
asserts.isapprox(X(:), [1; 2; 2; 2], 1e-12);
% the exact value 2 is stored as the interval (2 - eps(2), 2]
[F, X] = ecdf([1 2; 3 4; 2 2]);
asserts.isequal(X, [1, 2 - eps(2); 2 - eps(2), 2; 3, 4]);
[F, X] = ecdf(single([1 2; 3 4; 2 2]));
asserts.isequal(X(2, :), [single(2) - eps(single(2)), single(2)]);
%=============================================================================
% a one-row matrix is a vector
[F, X] = ecdf([2 3]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [2; 2; 3], 1e-12);
[F, X] = ecdf([2; 3]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.5; 1], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [2; 2; 3], 1e-12);
%=============================================================================
% EM steps from uniform masses, stopped when the norm of the cdf change is below Tolerance
lastwarn('');
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2], 'IterationLimit', 3);
[msg, id] = lastwarn();
asserts.isequal(id, 'Nelson:statistics:iterationLimitReached');
asserts.isequal(msg, _('Iteration limit reached before convergence.'));
asserts.isapprox(F, [0; 0.290831812068304; 0.573644645540885; 0.710067657075617; 1], 1e-12);
asserts.isequal(X, [-Inf 0; 0 1; 1 2; 2 3; 3 4]);
state = warning('off', 'Nelson:statistics:iterationLimitReached');
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2], 'Tolerance', 0.1);
asserts.isequal(size(F), [5 1]);
ref = [0; 0.285714285714286; 0.547619047619048; 0.738095238095238; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [5 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 0; 1; 2; 3; 4], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'IterationLimit', 5);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206017741007169; 0.337342893351542; 0.461416369365449; 0.559064283506947; 0.634487965068649; ...
  0.707446436461165; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206151799844878; 0.317539720825754; 0.500001537415804; 0.603072404082882; 0.635079323020697; ...
  0.635079363149166; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6, 'Tolerance', ...
  1e-6);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206147309508005; 0.317543479056201; 0.500017486055981; 0.603040804309242; 0.635087500045264; ...
  0.635090339466512; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6, 'Tolerance', ...
  1e-8);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206152309543154; 0.317539124200445; 0.500000149803793; 0.603075799964799; 0.635078232969736; ...
  0.635078233449954; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6, 'Tolerance', ...
  1e-5);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206120430948338; 0.317539545367747; 0.500178678069133; 0.602793903749613; 0.635103640965382; ...
  0.635211616856077; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6, 'Tolerance', ...
  1e-4);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206021113963016; 0.317652056212968; 0.500452189234284; 0.601232307131368; 0.635037378143745; ...
  0.636675931885769; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6, ...
  'IterationLimit', 100);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206088153775042; 0.317528375557582; 0.500388065949323; 0.60237539234371; 0.635084064613591; ...
  0.635517234493403; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 1e6, ...
  'IterationLimit', 1000, 'Tolerance', 1e-12);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.20615236757444; 0.317539052975054; 0.500000000014817; 0.603076183751895; 0.63507810594852; ...
  0.63507810594852; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'IterationLimit', 6);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.205719710475914; 0.336498183435423; 0.465030720454375; 0.563155846051732; 0.63468983163961; ...
  0.699293213214486; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9], 'ICMFrequency', 0);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.206151799844878; 0.317539720825754; 0.500001537415804; 0.603072404082882; 0.635079323020697; ...
  0.635079363149166; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 5; 6; 0; 1; 2; 3; 4; 5; 6; 7], 1e-12);
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2], 'ICMFrequency', 1e6, 'Tolerance', 1e-6);
asserts.isequal(size(F), [5 1]);
ref = [0; 0.256030606299672; 0.646368308849278; 0.646402045476845; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [5 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 0; 1; 2; 3; 4], 1e-12);
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2], 'ICMFrequency', 1e6);
asserts.isequal(size(F), [5 1]);
ref = [0; 0.256025552341333; 0.646383316436912; 0.646386739227158; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [5 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 0; 1; 2; 3; 4], 1e-12);
%=============================================================================
warning(state);
%=============================================================================
% default ICM steps
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.256024928020526; 0.646385027249828; 1], 1e-12, 1e-6);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 3; 0; 1; 2; 4], 1e-12);
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2], 'Frequency', [1 2 1 3 1 2 1]);
asserts.isequal(size(F), [5 1]);
ref = [0; 0.375000135180812; 0.66666610055335; 0.791666912217244; 1];
asserts.isapprox(F, ref, 1e-12, 1e-6);
asserts.isequal(size(X), [5 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 0; 1; 2; 3; 4], 1e-12);
[F, X] = ecdf([0 3; 1 4; 2 5; 0 2; 1 6; 4 7; 5 Inf; 3 8; -Inf 1; 6 9]);
asserts.isequal(size(F), [7 1]);
ref = [0; 0.206151879480777; 0.317540235928129; 0.499999559383251; 0.603074274625475; 0.635079072502874; 1];
asserts.isapprox(F, ref, 1e-12, 1e-6);
asserts.isequal(size(X), [7 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 2; 3; 4; 6; 0; 1; 2; 3; 4; 5; 7], 1e-12);
[F, X] = ecdf([0 2; 1 3; 2 4; 0 1; 3 5; 1 Inf; -Inf 2]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.256024928020526; 0.646385027249828; 1], 1e-12, 1e-6);
asserts.isequal(size(X), [4 2]);
asserts.isapprox(X(:), [-Inf; 0; 1; 3; 0; 1; 2; 4], 1e-12);
%=============================================================================
% single data give single results
[F, X] = ecdf(single([1 2; 3 4; 2 2]));
asserts.isequal(class(F), 'single');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.666666686534882; 1], 1e-6);
asserts.isequal(class(X), 'single');
asserts.isequal(size(X), [3 2]);
asserts.isapprox(X(:), [1; 1.99999976158142; 3; 1.99999976158142; 2; 4], 1e-6);
[F, X] = ecdf(single([1 2; 3 4; 2 2; 0 0]));
asserts.isequal(class(F), 'single');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.75; 1], 1e-6);
asserts.isequal(class(X), 'single');
asserts.isequal(size(X), [4 2]);
ref = [-1.40129846432482e-45; -1.40129846432482e-45; 1.99999976158142; 3; -1.40129846432482e-45; 0; 2; 4];
asserts.isapprox(X(:), ref, 1e-6);
%=============================================================================
% errors
asserts.checkerror('[F, X, FLO] = ecdf([1 2; 3 4; 2 2]);', ...
  _('Confidence bounds are not available for interval-censored data.'));
msg = _('Each row of Y must satisfy Y(:,1) <= Y(:,2) and contain at most one infinite value.');
asserts.checkerror('ecdf([2 1; 3 4])', msg);
asserts.checkerror('ecdf([Inf Inf; 2 3])', msg);
asserts.checkerror('ecdf([-Inf Inf; 1 2])', msg);
asserts.checkerror('ecdf([-Inf -Inf; 1 2])', msg);
msg = sprintf(_('%s must be a positive integer scalar.'), 'IterationLimit');
asserts.checkerror('ecdf([1 2; 3 4], ''IterationLimit'', 0)', msg);
asserts.checkerror('ecdf([1 2; 3 4], ''IterationLimit'', 2.5)', msg);
asserts.checkerror('ecdf([1 2; 3 4], ''Tolerance'', 0)', sprintf(_('%s must be a positive scalar.'), 'Tolerance'));
asserts.checkerror('ecdf([1 2; 3 4], ''ICMFrequency'', -1)', ...
  sprintf(_('%s must be a nonnegative integer scalar.'), 'ICMFrequency'));
%=============================================================================
