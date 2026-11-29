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
% A surface with a face colour and edges coloured by its data draws each edge in the colour
% of its cell: the faces come in row strips and the edges in cells, and the two are walked
% apart. No edge takes a colour from another strip (parula has no pure red).
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
h = surf(peaks(20));
h.FaceColor = [1 1 1];
h.EdgeColor = 'flat';
drawnow();
frame = getframe(f);
close(f);
rgb = double(frame.cdata);
red = rgb(:, :, 1) > 180 & rgb(:, :, 2) < 80 & rgb(:, :, 3) < 80;
asserts.isequal(nnz(red), 0);
% the edges are drawn: some pixels take the colours of the colormap
blueish = rgb(:, :, 3) > 150 & rgb(:, :, 1) < 120;
asserts.istrue(nnz(blueish) > 100);
