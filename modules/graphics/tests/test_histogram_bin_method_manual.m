%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A bin count or width fixes the bins: BinMethod turns manual and later
% changes of Data or Normalization keep the bins.
x = [0.1 0.5 1.2 2.2 2.3 3.9 4.1 4.4 5 6.7];
f = figure('Visible', 'off');
h = histogram(x, 4);
asserts.isequal(char(h.BinMethod), 'manual');
asserts.isequal(h.NumBins, 4);
%=============================================================================
h = histogram(x);
asserts.isequal(char(h.BinMethod), 'auto');
asserts.isequal(h.BinEdges, [0 3 6 9]);
% at its current value too
h.BinWidth = 3;
asserts.isequal(char(h.BinMethod), 'manual');
asserts.isequal(h.BinEdges, [0 3 6 9]);
h.Normalization = 'countdensity';
asserts.isequal(h.BinEdges, [0 3 6 9]);
asserts.isapprox(h.Values, [5 4 1] / 3, 1e-12);
h.Data = [x 9];
asserts.isequal(h.BinEdges, [0 3 6 9]);
h.BinMethod = 'auto';
asserts.isequal(h.BinEdges, [0 5 10]);
%=============================================================================
% DisplayStyle switches the colours to the ones of the style
h.DisplayStyle = 'stairs';
asserts.isequal(char(h.FaceColor), 'none');
asserts.isequal(char(h.EdgeColor), 'auto');
h.DisplayStyle = 'bar';
asserts.isequal(char(h.FaceColor), 'auto');
asserts.isapprox(h.EdgeColor, [33 33 33] / 255, 1e-12);
h.FaceColor = [1 0 0];
h.DisplayStyle = 'stairs';
asserts.isequal(char(h.FaceColor), 'none');
asserts.isequal(char(h.EdgeColor), 'auto');
delete(f);
%=============================================================================
