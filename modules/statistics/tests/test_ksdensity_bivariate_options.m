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
a = mod((1:40)' * 0.618034, 1);
b = mod((1:40)' * 0.414214 + 0.1, 1);
g1 = sqrt(2) * erfinv(2 * a - 1);
g2 = sqrt(2) * erfinv(2 * b - 1);
X = [g1, 0.5 * g1 + g2];
P = exp(X);
U = [a, b];
S = [1 2; 2 1; 3 5; 4 4; 6 2];
T = [1 2; 2 3; 3 3; 4 6; 5 5; 2.5 1; 3.5 4];
%=============================================================================
% default 30-by-30 grid listed column by column, bandwidth from the median absolute deviation
[f, xi, bw] = ksdensity(S);
asserts.isequal(size(f), [900 1]);
ref = [2.93824353665452e-07, 8.71334881822167e-07, 9.59339667453701e-07, 0.000276753548830773, ...
  2.21770133906381e-10];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-2.40129499480384, -2.40129499480384; -2.40129499480384, -2.02879189171392; -1.99430913309323, ...
  -2.40129499480384; 9.40129499480384, 8.40129499480384];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% many grid points: the normal kernel skips data more than 4 bandwidths away
[f, xi, bw] = ksdensity(X);
asserts.isequal(size(f), [900 1]);
ref = [4.84142918420138e-08, 3.54057360713873e-07, 1.83060120533259e-07, 0.000127149453904675, 0];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-3.81909888108615, -4.3962140349546; -3.81909888108615, -4.07719703749933; -3.56239174234017, ...
  -4.3962140349546; 3.62540814254721, 4.85527889124822];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.532507758580173, 0.597012677734245];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% density at given points
[f, xi, bw] = ksdensity(S, [1 2; 3 4; 0 0]);
asserts.isequal(size(f), [3 1]);
ref = [0.0364546122422647; 0.0353328117307591; 0.00708255893023478];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(xi), [3 2]);
ref = [1, 2; 3, 4; 0, 0];
asserts.isapprox(xi, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.0807046413250005; 0.384878990532466];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% survivor function
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Function', 'survivor');
asserts.isequal(size(f), [2 1]);
ref = [0.919295358674999; 0.615121009467533];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% scalar bandwidth used for both columns
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Bandwidth', 0.7);
asserts.isequal(size(f), [2 1]);
ref = [0.0734013552035659; 0.0468512695161552];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.7, 0.7];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% one bandwidth per column
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Bandwidth', [0.7 1.3]);
asserts.isequal(size(f), [2 1]);
ref = [0.0444005062214055; 0.0396902873843797];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.7, 1.3];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% a column of bandwidths keeps its shape
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Bandwidth', [0.7; 1.3]);
asserts.isequal(size(f), [2 1]);
ref = [0.0444005062214055; 0.0396902873843797];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [2 1]);
ref = [0.7; 1.3];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% normal-approx is the default
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Bandwidth', 'normal-approx');
asserts.isequal(size(f), [2 1]);
ref = [0.0364546122422647; 0.0353328117307591];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% positive support: log transform of both columns
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Support', 'positive');
asserts.isequal(size(f), [2 1]);
ref = [0.0552579245205942; 0.0160220831843281];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.459702147591966, 0.785866011966978];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% bounded support: logit transform
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Support', [0 0; 10 10]);
asserts.isequal(size(f), [2 1]);
ref = [0.0518058888545792; 0.02132831407574];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 0.919404295183932];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% support bounded in the first column only
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Support', [0 -Inf; Inf Inf]);
asserts.isequal(size(f), [2 1]);
ref = [0.0746274952384475; 0.0325764746648613];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.459702147591966, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% reflection at both bounds of both columns
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Support', [0 0; 10 10], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [2 1]);
ref = [0.0427761486239186; 0.0353442352691168];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% nonnegative support with reflection
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Support', 'nonnegative', 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [2 1]);
ref = [0.0427761486239186; 0.0353442352691168];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% weights
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Weights', [1 2 3 4 5]);
asserts.isequal(size(f), [2 1]);
ref = [0.0162078622691359; 0.0401285285502515];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% box kernel
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', 'box');
asserts.isequal(size(f), [2 1]);
ref = [0.0259317994811517; 0.0259317994811517];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% triangle kernel
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', 'triangle');
asserts.isequal(size(f), [2 1]);
ref = [0.0365507451941337; 0.0352191282605994];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% epanechnikov kernel
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', 'epanechnikov');
asserts.isequal(size(f), [2 1]);
ref = [0.0299847623420133; 0.0320572504165308];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% custom kernel: product of its values over the columns
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', @(z) exp(-abs(z)) / 2);
asserts.isequal(size(f), [2 1]);
ref = [0.0469812117304457; 0.0349601473052515];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% box kernel cdf
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', 'box', 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.0870341002594242; 0.4];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% rows with NaN are ignored
[f, xi, bw] = ksdensity([S; NaN 1; 2 NaN], [1 2; 3 4]);
asserts.isequal(size(f), [2 1]);
ref = [0.0364546122422647; 0.0353328117307591];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% unit square support
[f, xi, bw] = ksdensity(U, [0.1 0.2; 0.5 0.5; 0.9 0.99], 'Support', [0 0; 1 1]);
asserts.isequal(size(f), [3 1]);
ref = [1.30061923417163; 0.763279614797444; 1.1302516053712];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.866839352206298, 0.872198451957988];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% unit square support with reflection
[f, xi, bw] = ksdensity(U, [0.1 0.2; 0.5 0.5; 0.9 0.99], 'Support', [0 0; 1 1], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [3 1]);
ref = [1.11880362120554; 1.02949058337578; 0.82649170312375];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.197786461627703, 0.194524373142135];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% unit square support cdf
[f, xi, bw] = ksdensity(U, [0.1 0.2; 0.5 0.5; 0.9 0.99], 'Support', [0 0; 1 1], 'Function', 'cdf');
asserts.isequal(size(f), [3 1]);
ref = [0.0337264105368657; 0.246137458812914; 0.86020161203253];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.866839352206298, 0.872198451957988];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% unit square support cdf with reflection
[f, xi, bw] = ksdensity(U, [0.1 0.2; 0.5 0.5; 0.9 0.99], 'Support', [0 0; 1 1], 'BoundaryCorrection', ...
  'reflection', 'Function', 'cdf');
asserts.isequal(size(f), [3 1]);
ref = [0.0225759843480178; 0.246239050702606; 0.893857361870882];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.197786461627703, 0.194524373142135];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% density outside the support is zero
[f, xi, bw] = ksdensity(S, [-1 2; 11 4; 3 4], 'Support', [0 0; 10 10]);
asserts.isequal(size(f), [3 1]);
ref = [0; 0; 0.02132831407574];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 0.919404295183932];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf outside the support
[f, xi, bw] = ksdensity(S, [-1 2; 11 4; 3 4; -1 -1; 11 11], 'Support', [0 0; 10 10], 'Function', 'cdf');
asserts.isequal(size(f), [5 1]);
ref = [0; 1; 0.387029164356458; 0; 1];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 0.919404295183932];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% constant data give unit bandwidths
[f, xi, bw] = ksdensity([1 1; 1 1; 1 1], [1 1; 2 2]);
asserts.isequal(size(f), [2 1]);
ref = [0.159154943091895; 0.0585498315243192];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1, 1];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% an empty two-column matrix of points selects the default grid
[f, xi, bw] = ksdensity(S, zeros(0, 2));
asserts.isequal(size(f), [900 1]);
ref = [2.93824353665452e-07, 8.71334881822167e-07, 9.59339667453701e-07, 0.000276753548830773, ...
  2.21770133906381e-10];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-2.40129499480384, -2.40129499480384; -2.40129499480384, -2.02879189171392; -1.99430913309323, ...
  -2.40129499480384; 9.40129499480384, 8.40129499480384];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% custom kernel cdf
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', @(z) exp(-abs(z)) / 2, 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.0603907334758285; 0.0449385799221299];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% a two-element row is a vector
[f, xi, bw] = ksdensity(S(1, :), [1 2]);
asserts.isequal(size(f), [1 2]);
ref = [0.391900931271802, 0.391900931271802];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(xi), [1 2]);
ref = [1, 2];
asserts.isapprox(xi, ref, 1e-10);
asserts.isequal(size(bw), [1 1]);
ref = [0.683549230156952];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% default grid with a positive support
[f, xi, bw] = ksdensity(P, 'Support', 'positive');
asserts.isequal(size(f), [900 1]);
ref = [0.000178994072932731, 0, 0.00173878408007943, 0, 0];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [0.0219475693559162, 0.012323909582756; 0.0219475693559162, 4.44005413542993; 1.31567495391469, ...
  0.012323909582756; 37.5400417215603, 128.416500459151];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.532507758580173, 0.597012677734245];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% default grid with reflection in the unit square
[f, xi, bw] = ksdensity(U, 'Support', [0 0; 1 1], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [900 1]);
ref = [0, 0, 0, 0, 0];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [0, 0; 0, 0.0344827586206897; 0.0344827586206897, 0; 1, 1];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.197786461627703, 0.194524373142135];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% default grid cdf
[f, xi, bw] = ksdensity(S, 'Function', 'cdf');
asserts.isequal(size(f), [900 1]);
ref = [2.79681686033373e-08, 9.04420879776538e-08, 1.00400584828529e-07, 0.546106619545524, 0.999449488394164];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-2.40129499480384, -2.40129499480384; -2.40129499480384, -2.02879189171392; -1.99430913309323, ...
  -2.40129499480384; 9.40129499480384, 8.40129499480384];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% default grid with one bandwidth per column
[f, xi, bw] = ksdensity(S, 'Bandwidth', [0.5 2]);
asserts.isequal(size(f), [900 1]);
ref = [7.74837266339657e-07, 1.95843542723824e-06, 3.49485093434083e-06, 0.000302913391454156, ...
  1.41675051226369e-08];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-0.5, -5; -0.5, -4.44827586206897; -0.224137931034483, -5; 7.5, 11];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.5, 2];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf on and outside the bounds
[f, xi, bw] = ksdensity(S, [-1 2; 11 4; 3 -1; 4 11; -1 -1; 11 11; -1 11; 11 -1; 3 4], ...
  'Support', [0 0; 10 10], 'Function', 'cdf');
asserts.isequal(size(f), [9 1]);
ref = [0; 1; 0; 1; 0; 1; 1; 1; 0.387029164356458];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 0.919404295183932];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf on and outside the bounds with reflection
[f, xi, bw] = ksdensity(S, [-1 2; 11 4; 3 -1; 4 11; -1 -1; 11 11; -1 11; 11 -1; 3 4], ...
  'Support', [0 0; 10 10], 'BoundaryCorrection', 'reflection', 'Function', 'cdf');
asserts.isequal(size(f), [9 1]);
ref = [0; 1; 0; 1; 0; 1; 1; 1; 0.384836875698493];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% density on the bounds
[f, xi, bw] = ksdensity(S, [0 2; 10 4; 3 0; 4 10; 0 0; 10 10], 'Support', [0 0; 10 10]);
asserts.isequal(size(f), [6 1]);
ref = [0; 0; 0; 0; 0; 0];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 0.919404295183932];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf below a lower bound
[f, xi, bw] = ksdensity(S, [-1 2; 3 -1; -1 -1; 0 2], 'Support', 'positive', 'Function', 'cdf');
asserts.isequal(size(f), [4 1]);
ref = [0; 0; 0; 0];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.459702147591966, 0.785866011966978];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% a point with NaN has a zero density
[f, xi, bw] = ksdensity(S, [1 2; NaN 3; 3 4]);
asserts.isequal(size(f), [3 1]);
ref = [0.0364546122422647; 0; 0.0353328117307591];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% negative support with reflection
[f, xi, bw] = ksdensity(-S, [-1 -2; -3 -4], 'Support', 'negative', 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [2 1]);
ref = [0.0427761486239186; 0.0353442352691168];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% negative weights cannot make the density negative
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Weights', [-1 2 1 1 1]);
asserts.isequal(size(f), [2 1]);
ref = [0; 0.0420428924625987];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% an infinite bandwidth gives a zero density
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Bandwidth', [0.5 Inf]);
asserts.isequal(size(f), [2 1]);
ref = [0; 0];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.5, Inf];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% grid with a support bounded in the first column only
[f, xi, bw] = ksdensity(S, 'Support', [0 -Inf; 10 Inf]);
asserts.isequal(size(f), [900 1]);
ref = [1.84509978639874e-06, 6.04061340196234e-06, 5.94161408998165e-05, 0.00013143508828979, ...
  4.19273286452719e-09];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [0.174551599475335, -2.40129499480384; 0.174551599475335, -2.02879189171392; 0.480144927406655, ...
  -2.40129499480384; 9.03675810948363, 8.40129499480384];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% grid with reflection at a lower bound of the second column
[f, xi, bw] = ksdensity(S, 'Support', [-Inf 0; Inf Inf], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [900 1]);
ref = [0, 0.000141760776542109, 0, 0.000276753548830788, 2.21770133906527e-10];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-2.40129499480384, 0; -2.40129499480384, 0.289699827407029; -1.99430913309323, 0; 9.40129499480384, ...
  8.40129499480384];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% grid with upper bounds only
[f, xi, bw] = ksdensity(S, 'Support', [-Inf -Inf; 10 10]);
asserts.isequal(size(f), [900 1]);
ref = [0, 0, 0, 0, 0];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [NaN, NaN; NaN, NaN; NaN, NaN; NaN, NaN];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1, 1];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% the last value of a repeated option wins
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Function', 'pdf', 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.0807046413250005; 0.384878990532466];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% zero weights give a zero density
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Weights', [0 0 0 0 0]);
asserts.isequal(size(f), [2 1]);
ref = [0; 0];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf with a negative weight
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Weights', [-1 2 1 1 1], 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.014182480375152; 0.221160051456868];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf at points with NaN
[f, xi, bw] = ksdensity(S, [NaN 2; 3 NaN; 1 2], 'Function', 'cdf');
asserts.isequal(size(f), [3 1]);
ref = [1; 1; 0.0807046413250005];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% survivor function at points with NaN
[f, xi, bw] = ksdensity(S, [NaN 2; 3 NaN; 1 2], 'Function', 'survivor');
asserts.isequal(size(f), [3 1]);
ref = [0; 0; 0.919295358674999];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% density at infinite points
[f, xi, bw] = ksdensity(S, [Inf 2; -Inf 2; 2 Inf; 2 -Inf; Inf Inf]);
asserts.isequal(size(f), [5 1]);
ref = [0; 0; 0; 0; 0];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% cdf at infinite points
[f, xi, bw] = ksdensity(S, [Inf 2; -Inf 2; 2 Inf; 2 -Inf; Inf Inf], 'Function', 'cdf');
asserts.isequal(size(f), [5 1]);
ref = [1; 0; 1; 0; 1];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% box kernel cdf with a positive support
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Function', 'cdf', 'Kernel', 'box', 'Support', 'positive');
asserts.isequal(size(f), [2 1]);
ref = [0.0597693286487346; 0.385353743059087];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.459702147591966, 0.785866011966978];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% weighted cdf with reflection
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Weights', [1 2 3 4 5], 'Support', [0 0; 10 10], ...
  'BoundaryCorrection', 'reflection', 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.0353261350311614; 0.21465683257257];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% triangle kernel cdf with a bounded support
[f, xi, bw] = ksdensity(S, [1 2; 3 4], 'Kernel', 'triangle', 'Support', [0 0; 10 10], 'Function', 'cdf');
asserts.isequal(size(f), [2 1]);
ref = [0.0667709671452408; 0.383746204818951];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [0.611095366719624, 0.919404295183932];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% weights summing to zero give a cdf of 1
[f, xi, bw] = ksdensity(S, [1 2; 3 4; 0 0; 9 9], 'Weights', [-5 2 1 1 1], 'Function', 'cdf');
asserts.isequal(size(f), [4 1]);
ref = [1; 1; 1; 1];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% weights summing to zero give a survivor function of 0
[f, xi, bw] = ksdensity(S, [1 2; 3 4; 0 0; 9 9], 'Weights', [-5 2 1 1 1], 'Function', 'survivor');
asserts.isequal(size(f), [4 1]);
ref = [0; 0; 0; 0];
asserts.isapprox(f, ref, 1e-10);
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% a column of bandwidths: the second grid uses the first column limits, clipped by reflection
[f, xi, bw] = ksdensity(T, 'Bandwidth', [0.5; 1], 'Support', [0 0; 10 10], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [900 1]);
ref = [0, 0, 0, 0.00140447068766447, 5.63472875217119e-06];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [0, 0; 0, 0.275862068965517; 0.224137931034483, 0; 6.5, 8];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [2 1]);
ref = [0.5; 1];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% a column of bandwidths with reflection at the bounds of the second column
[f, xi, bw] = ksdensity(T, 'Bandwidth', [0.5; 1], 'Support', [-Inf 0; Inf 7], 'BoundaryCorrection', 'reflection');
asserts.isequal(size(f), [900 1]);
ref = [0, 0.000148589460205861, 0, 0, 0];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [-0.5, 0; -0.5, 0.241379310344828; -0.258620689655172, 0; 6.5, 7];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [2 1]);
ref = [0.5; 1];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% a column of bandwidths with a logit transform per column
[f, xi, bw] = ksdensity(T, 'Bandwidth', [0.5; 1], 'Support', [0 0.5; 10 10]);
asserts.isequal(size(f), [900 1]);
ref = [8.33656553094482e-05, 0.00183909769929821, 0.00147418950846534, 0.00155379969516665, ...
  7.74212695117121e-06];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-10);
asserts.isequal(size(xi), [900 2]);
ref = [0.241924548687968, 0.552263898136115; 0.241924548687968, 0.862511839745667; 0.515504556041364, ...
  0.552263898136115; 8.17574476193644, 9.54945420481312];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-10);
asserts.isequal(size(bw), [2 1]);
ref = [0.5; 1];
asserts.isapprox(bw, ref, 1e-10);
%=============================================================================
% single data give single results
[f, xi, bw] = ksdensity(single(S), [1 2; 3 4]);
asserts.isequal(class(f), 'double');
asserts.isequal(size(f), [2 1]);
ref = [0.036454614251852; 0.0353328138589859];
asserts.isapprox(f, ref, 1e-5);
asserts.isequal(class(xi), 'double');
asserts.isequal(class(bw), 'single');
asserts.isequal(size(bw), [1 2]);
ref = [1.13376498222351, 1.13376498222351];
asserts.isapprox(bw, ref, 1e-5);
%=============================================================================
% single points give single results
[f, xi, bw] = ksdensity(S, single([1 2; 3 4]));
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [2 1]);
ref = [0.036454614251852; 0.0353328138589859];
asserts.isapprox(f, ref, 1e-5);
asserts.isequal(class(xi), 'single');
asserts.isequal(class(bw), 'double');
asserts.isequal(size(bw), [1 2]);
ref = [1.13376499826795, 1.13376499826795];
asserts.isapprox(bw, ref, 1e-5);
%=============================================================================
% a single bandwidth gives single results
[f, xi, bw] = ksdensity(S, 'Bandwidth', single(0.5));
asserts.isequal(class(f), 'single');
asserts.isequal(size(f), [900 1]);
ref = [1.05422648388753e-08, 7.23968867077929e-08, 9.5120185505948e-08, 0.00108843413181603, ...
  1.08719027973029e-17];
asserts.isapprox(f([1 2 31 450 900])', ref, 1e-5);
asserts.isequal(class(xi), 'single');
asserts.isequal(size(xi), [900 2]);
ref = [-0.5, -0.5; -0.5, -0.25862067937851; -0.224137932062149, -0.5; 7.5, 6.5];
asserts.isapprox(xi([1 2 31 900], :), ref, 1e-5);
asserts.isequal(class(bw), 'single');
asserts.isequal(size(bw), [1 2]);
ref = [0.5, 0.5];
asserts.isapprox(bw, ref, 1e-5);
%=============================================================================
% options of vector data only
asserts.checkerror('ksdensity(S, ''NumPoints'', 3)', _('Unknown option.'));
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Censoring'', [0 0 1 0 0])', _('Unknown option.'));
msg = _('Function must be ''pdf'', ''cdf'' or ''survivor'' for two-column data.');
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Function'', ''cumhazard'')', msg);
asserts.checkerror('ksdensity(S, [0.2 0.5], ''Function'', ''icdf'')', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Bandwidth'', ''plug-in'')', ...
  _('The plug-in bandwidth is not supported for two-column data.'));
%=============================================================================
% errors
msg = _('Points must be a nonempty real two-column matrix.');
asserts.checkerror('ksdensity(S, [1 2 3 4])', msg);
asserts.checkerror('ksdensity(S, [1; 2])', msg);
asserts.checkerror('ksdensity(S, complex([1 2; 3 4]))', msg);
msg = _('Bandwidth must be a positive scalar or a two-element vector.');
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Bandwidth'', [0.7 1.3 2])', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Bandwidth'', [0.5 1; 1 1])', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Bandwidth'', [0.7 -1])', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Bandwidth'', [0.5 NaN])', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Bandwidth'', 0)', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Support'', [0 10])', ...
  _('Support must be a 2-by-2 matrix of lower and upper bounds.'));
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Support'', [0 10; 0 10])', ...
  _('Each lower bound of the support must be less than its upper bound.'));
msg = _('X values must be strictly inside the support.');
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Support'', [1 0; 10 10])', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Support'', [0 0; 6 10])', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Support'', ''negative'', ''BoundaryCorrection'', ''reflection'')', msg);
asserts.checkerror('ksdensity(S, [1 2; 3 4], ''Support'', ''nonnegative'')', ...
  _('BoundaryCorrection must be ''reflection'' when Support is ''nonnegative'' or ''negative''.'));
msg = sprintf(_('Unsupported %s.'), 'plot function');
asserts.checkerror('ksdensity(S, ''PlotFcn'', ''mesh'')', msg);
asserts.checkerror('ksdensity(S, ''PlotFcn'', ''sur'')', msg);
msg = _('X must be a nonempty real vector or two-column matrix of class double or single.');
asserts.checkerror('ksdensity([S, S(:, 1)])', msg);
asserts.checkerror('ksdensity(complex(S))', msg);
asserts.checkerror('ksdensity(zeros(0, 2))', msg);
%=============================================================================
