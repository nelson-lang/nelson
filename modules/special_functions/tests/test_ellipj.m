%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('ellipj'), 3)
asserts.isequal(nargout('ellipj'), 3)
%=============================================================================
% tabulated value: sn(0.20 | 0.81) = 0.19762
[SN, CN, DN] = ellipj(0.2, 0.81);
asserts.isapprox(SN, 0.19762, 1e-5);
asserts.isapprox(CN, 0.98028, 1e-5);
asserts.isapprox(DN, 0.98406, 1e-5);
%=============================================================================
% degenerate parameters
u = linspace(-3, 3, 61);
[SN, CN, DN] = ellipj(u, 0);
asserts.isapprox(SN, sin(u), 1e-14);
asserts.isapprox(CN, cos(u), 1e-14);
asserts.isequal(DN, ones(size(u)));
[SN, CN, DN] = ellipj(u, 1);
asserts.isapprox(SN, tanh(u), 1e-14);
asserts.isapprox(CN, sech(u), 1e-14);
asserts.isapprox(DN, sech(u), 1e-14);
%=============================================================================
% identities: sn^2 + cn^2 = 1 and dn^2 + m sn^2 = 1
[U, M] = meshgrid(linspace(-5, 5, 41), linspace(0, 1, 21));
[SN, CN, DN] = ellipj(U, M);
asserts.isequal(size(SN), size(U));
asserts.istrue(max(max(abs(SN .^ 2 + CN .^ 2 - 1))) < 1e-13);
asserts.istrue(max(max(abs(DN .^ 2 + M .* SN .^ 2 - 1))) < 1e-13);
%=============================================================================
% quarter period: sn(K) = 1, cn(K) = 0, dn(K) = sqrt(1 - m)
m = [0.1 0.3 0.5 0.7 0.9];
K = ellipke(m);
[SN, CN, DN] = ellipj(K, m);
asserts.isapprox(SN, ones(1, 5), 1e-13);
asserts.istrue(max(abs(CN)) < 1e-7);
asserts.isapprox(DN, sqrt(1 - m), 1e-13);
% period 4K of sn and cn, 2K of dn
[SN1, CN1, DN1] = ellipj(0.37, 0.6);
K = ellipke(0.6);
[SN2, CN2, DN2] = ellipj(0.37 + 4 * K, 0.6);
[SN3, CN3, DN3] = ellipj(0.37 + 2 * K, 0.6);
asserts.isapprox(SN2, SN1, 1e-12);
asserts.isapprox(CN2, CN1, 1e-12);
asserts.isapprox(DN3, DN1, 1e-12);
asserts.isapprox(SN3, -SN1, 1e-12);
%=============================================================================
% inverse of the incomplete integral of the first kind
phi = 0.7;
m = 0.6;
u = integral(@(t) 1 ./ sqrt(1 - m * sin(t) .^ 2), 0, phi);
[SN, CN, DN] = ellipj(u, m);
asserts.isapprox(SN, sin(phi), 1e-9);
asserts.isapprox(CN, cos(phi), 1e-9);
asserts.isapprox(DN, sqrt(1 - m * sin(phi) ^ 2), 1e-9);
%=============================================================================
% parity: sn odd, cn and dn even
[SN1, CN1, DN1] = ellipj(1.3, 0.4);
[SN2, CN2, DN2] = ellipj(-1.3, 0.4);
asserts.isequal(SN2, -SN1);
asserts.isequal(CN2, CN1);
asserts.isequal(DN2, DN1);
%=============================================================================
% scalar expansion, size and class
[SN, CN, DN] = ellipj(0.5, [0 0.5 1]);
asserts.isequal(size(SN), [1 3]);
asserts.isapprox(SN(1), sin(0.5), 1e-14);
asserts.isapprox(SN(3), tanh(0.5), 1e-14);
[SN, CN, DN] = ellipj(reshape(linspace(0, 1, 24), 2, 3, 4), 0.5);
asserts.isequal(size(SN), [2 3 4]);
asserts.isequal(size(CN), [2 3 4]);
asserts.isequal(size(DN), [2 3 4]);
SN = ellipj(0.5, 0.3);
asserts.isequal(class(SN), 'double');
[SN, CN, DN] = ellipj(single(0.5), [0 0.5 1]);
asserts.isequal(class(SN), 'single');
asserts.isequal(class(CN), 'single');
asserts.isequal(class(DN), 'single');
asserts.isapprox(SN(1), single(sin(0.5)), 1e-6);
[SN, CN, DN] = ellipj(0.5, single(0.3));
asserts.isequal(class(DN), 'single');
[SN, CN, DN] = ellipj(zeros(0, 3), 0.5);
asserts.isequal(size(SN), [0 3]);
asserts.isequal(size(CN), [0 3]);
asserts.isequal(size(DN), [0 3]);
%=============================================================================
% NaN and tolerance
[SN, CN, DN] = ellipj([NaN 0.5], [0.5 NaN]);
asserts.istrue(all(isnan(SN)) && all(isnan(CN)) && all(isnan(DN)));
[SN1, CN1, DN1] = ellipj(0.8, 0.7);
[SN2, CN2, DN2] = ellipj(0.8, 0.7, 1e-3);
asserts.istrue(abs(SN2 - SN1) < 1e-3);
asserts.istrue(abs(CN2 - CN1) < 1e-3);
asserts.istrue(abs(DN2 - DN1) < 1e-3);
%=============================================================================
% errors
asserts.checkerror('SN = ellipj(1, 1.5);', _('M must be in the range 0 <= M <= 1.'));
asserts.checkerror('SN = ellipj(1, -0.5);', _('M must be in the range 0 <= M <= 1.'));
asserts.checkerror('SN = ellipj([1 2 3], [0.1 0.2]);', _('U and M must be the same size.'));
asserts.checkerror('SN = ellipj(1 + i, 0.5);', _('Input argument must be dense and real.'));
asserts.checkerror('SN = ellipj(1, 0.5 + i);', _('Input argument must be dense and real.'));
asserts.checkerror('SN = ellipj(1, 0.5, -1);', _('TOL must be a real nonnegative scalar.'));
asserts.checkerror('SN = ellipj(1);', _('Not enough input arguments.'));
%=============================================================================
