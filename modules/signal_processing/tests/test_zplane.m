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
% zeros and poles given as column vectors
f = figure('Visible', 'off');
z = [0.5; -0.5];
p = [0.9 * exp(1i * pi / 4); 0.9 * exp(-1i * pi / 4)];
[hz, hp, ht] = zplane(z, p);
asserts.isequal(size(hz), [1 1]);
asserts.isequal(size(hp), [1 1]);
asserts.isequal(size(ht), [3 1]);
asserts.isequal(hz.Type, 'line');
asserts.isequal(hz.Marker, 'o');
asserts.isequal(hp.Marker, 'x');
asserts.isapprox(hz.XData(:), real(z), 1e-15, 1e-15);
asserts.isapprox(hz.YData(:), imag(z), 1e-15, 1e-15);
asserts.isapprox(hp.XData(:), real(p), 1e-15, 1e-15);
asserts.isapprox(hp.YData(:), imag(p), 1e-15, 1e-15);
% unit circle
asserts.isapprox(ht(1).XData .^ 2 + ht(1).YData .^ 2, ones(size(ht(1).XData)), 1e-14, 1e-14);
ax = gca();
asserts.isequal(ax.XLabel.String, 'Real Part');
asserts.isequal(ax.YLabel.String, 'Imaginary Part');
asserts.istrue(ax.XLim(1) < -1 && ax.XLim(2) > 1);
asserts.istrue(ax.YLim(1) < -1 && ax.YLim(2) > 1);
close(f);
%=============================================================================
% filter coefficients given as row vectors: 1 + 2 / z + 3 / z^2 over 1 - 0.5 / z
f = figure('Visible', 'off');
[hz, hp] = zplane([1 2 3], [1 -0.5]);
zerosOfFilter = roots([1 2 3]);
asserts.isapprox(sort(hz.YData(:)), sort(imag(zerosOfFilter)), 1e-13, 1e-13);
asserts.isapprox(hz.XData(:), real(zerosOfFilter), 1e-13, 1e-13);
% the shorter vector is completed with zeros: one pole at the origin
asserts.isapprox(sort(hp.XData(:)), [0; 0.5], 1e-13, 1e-13);
close(f);
%=============================================================================
% repeated zeros are labelled with their multiplicity
f = figure('Visible', 'off');
[hz, hp, ht] = zplane([0.5; 0.5; -0.5], 0.2);
asserts.isequal(size(ht), [4 1]);
asserts.isequal(ht(4).Type, 'text');
asserts.isequal(ht(4).String, '2');
close(f);
%=============================================================================
% matrices: one set of zeros and poles per column; axes as first argument
f = figure('Visible', 'off');
ax = axes('Parent', f);
[hz, hp] = zplane(ax, [0.5 0.2; -0.5 0.3], [0.1 0.4; 0.7 -0.6]);
asserts.isequal(size(hz), [2 1]);
asserts.isequal(size(hp), [2 1]);
asserts.isapprox(hz(2).XData(:), [0.2; 0.3], 1e-15, 1e-15);
asserts.isapprox(hp(2).XData(:), [0.4; -0.6], 1e-15, 1e-15);
asserts.istrue(isequal(hz(1).Parent, ax));
% no zero
[hz, hp] = zplane(ax, [], 0.5);
asserts.istrue(isempty(hz));
asserts.isequal(size(hp), [1 1]);
close(f);
%=============================================================================
asserts.checkerror('zplane(''abc'')', _('Filter objects are not supported: zeros and poles, or filter coefficients, expected.'));
asserts.checkerror('zplane(1, {1})', _('Zeros and poles, or filter coefficients, expected.'));
%=============================================================================
