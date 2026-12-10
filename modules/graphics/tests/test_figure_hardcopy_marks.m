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
% The selection handles are marks of the window: a copy of the figure (print, saveas,
% exportgraphics) leaves them out, getframe takes the window as it is.
close all
f = figure('Position', [100 100 400 300]);
l = plot(1:10, 'Color', [1 0 0], 'LineWidth', 2);
ax = gca;
ax.XTick = [];
ax.YTick = [];
box off
dark = @(im) sum(sum(im(:, :, 1) < 60 & im(:, :, 2) < 60 & im(:, :, 3) < 60));
printed = cell(1, 2);
framed = cell(1, 2);
states = {'off', 'on'};
for k = 1:2
  l.Selected = states{k};
  file = [tempdir(), 'hardcopy_marks_', states{k}, '.png'];
  print(f, file, '-dpng');
  printed{k} = dark(imread(file));
  delete(file);
  frame = getframe(f);
  framed{k} = dark(frame.cdata);
end
asserts.isequal(printed{2}, printed{1});
asserts.istrue(framed{2} > framed{1});
% the window shows them again after the copy
frame = getframe(f);
asserts.isequal(dark(frame.cdata), framed{2});
close all
%=============================================================================
