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
% <--WINDOWS ONLY-->
%=============================================================================
% A Courier font name is drawn and measured with Courier New, 0.6 em a
% character; Consolas and FixedWidth with Consolas, 0.55 em. The height of a
% line comes from the ascent and the descent the font gives for Windows.
% Fixedsys and Terminal, bitmap fonts, are drawn with the default face.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 600 400]);
ax = axes(f, 'Units', 'pixels', 'Position', [50 50 500 300], 'XLim', [0 500], 'YLim', [0 300]);
%=============================================================================
function e = textExtent(ax, str, fontName)
  if isempty(fontName)
    t = text(ax, 100, 150, str, 'FontSize', 20);
  else
    t = text(ax, 100, 150, str, 'FontSize', 20, 'FontName', fontName);
  end
  t.Units = 'pixels';
  e = t.Extent;
  delete(t);
end
%=============================================================================
% reference sizes at 20 points
cases = {'Courier', 160, 30; 'Courier New', 160, 30; 'Consolas', 147, 32; 'FixedWidth', 147, 32};
for k = 1:size(cases, 1)
  e = textExtent(ax, 'abcdefghij', cases{k, 1});
  % a width within a pixel: the reference rounds the hinted advances
  asserts.istrue(abs(e(3) - cases{k, 2}) <= 1);
  asserts.isequal(e(4), cases{k, 3});
end
%=============================================================================
% the same faces inside a marked-up 'tex' string
e = textExtent(ax, '{\fontname{Courier}abcdefghij}', '');
asserts.istrue(abs(e(3) - 167.406) < 0.5);
e = textExtent(ax, '{\fontname{Consolas}abcdefghij}', '');
asserts.istrue(abs(e(3) - 153.828) < 0.5);
% a bitmap font no face draws: the text falls back to the serif face
e = textExtent(ax, 'abcdefghij', 'Fixedsys');
asserts.isequal(e, textExtent(ax, 'abcdefghij', 'Times New Roman'));
close(f);
%=============================================================================
