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
% A bubble legend whose title is wider than its bubbles is as wide as the title and
% 4.5 points; giving Units converts its Position. Every expected value below was
% measured (560 x 420 figure).
%=============================================================================
titles = {'Size', 'Population in millions', 'A very long bubble legend title for the test', ...
  'A very long bubble legend title for the test and more words'};
widths = [121.6, 130.13, 247.73, 342.13];
for k = 1:numel(titles)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  bubblechart(1:5, 1:5, [1 5 10 20 40]);
  b = bubblelegend(titles{k});
  drawnow();
  normalizedPosition = b.Position;
  asserts.isequal(char(b.Units), 'normalized');
  b.Units = 'pixels';
  pixelPosition = b.Position;
  asserts.isapprox(pixelPosition(3), widths(k), 0, 2);
  asserts.isapprox(pixelPosition(3:4), normalizedPosition(3:4) .* [560 420], 0, 1e-6);
  asserts.isapprox(pixelPosition(4), 179.49, 0, 1);
  b.Units = 'normalized';
  asserts.isapprox(b.Position, normalizedPosition, 0, 1e-9);
  close(f);
end
%=============================================================================
