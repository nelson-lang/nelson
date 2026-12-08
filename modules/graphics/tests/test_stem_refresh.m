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
% A stem draws its lines again when one of its properties is set.
f = figure('Visible', 'off');
ax = axes(f);
h = stem(ax, 1:3);
state = h.RendererState;
markerLine = state.MarkerLine;
children = state.Renderer.Children;
stemLine = children(~arrayfun(@(c) isequal(c, markerLine), children));
%=============================================================================
h.Color = [1 0 0];
asserts.isequal(stemLine.Color, [1 0 0]);
asserts.isequal(markerLine.MarkerEdgeColor, [1 0 0]);
h.LineStyle = '--';
asserts.isequal(char(stemLine.LineStyle), '--');
h.LineWidth = 2;
asserts.isequal(stemLine.LineWidth, 2);
asserts.isequal(markerLine.LineWidth, 2);
h.Marker = '+';
asserts.isequal(char(markerLine.Marker), '+');
h.MarkerSize = 13;
asserts.isequal(markerLine.MarkerSize, 13);
%=============================================================================
h.BaseValue = 1;
y = stemLine.YData;
asserts.isequal(y(1), 1);
asserts.isequal(y(4), 1);
%=============================================================================
% an automatic face takes the resolved edge colour, 'none' included
h.MarkerFaceColor = 'auto';
asserts.isequal(markerLine.MarkerFaceColor, [1 0 0]);
h.MarkerEdgeColor = 'none';
asserts.isequal(char(markerLine.MarkerEdgeColor), 'none');
asserts.isequal(char(markerLine.MarkerFaceColor), 'none');
delete(f);
%=============================================================================
