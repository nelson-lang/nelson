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
% A legend row is one line of the legend font, its ascent and descent each
% rounded to a whole pixel, plus half a pixel; a marked-up label makes its row
% as high as its text. Sizes in pixels, as the reference gives them.
%=============================================================================
B = char(92);
cases = {{'a'}, [58 18]; {'{}a'}, [60.06 18.38]; {'a', 'b'}, [58 32.5]; ...
  {'{}a', '{}b'}, [60.06 33.25]; {'{}a', 'b'}, [60.06 32.88]; ...
  {[B 'bf a']}, [66.06 18.38]; {[B 'fontsize{16}a']}, [66.44 29.84]; ...
  {[B 'alpha']}, [60.22 18.38]};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  hold(ax, 'on');
  for j = 1:numel(cases{k, 1})
    plot(ax, 1:3, (1:3) + j);
  end
  l = legend(ax, cases{k, 1}{:}, 'Units', 'pixels');
  drawnow();
  asserts.isapprox(l.Position(3:4), cases{k, 2}, 0, 0.1);
  close(f);
end
%=============================================================================
% Without markup, at every font size, with a title band of one line and 4 pixels.
sizes = [7 8 9 10 11 12 14 16 18 20];
heights = [28 49; 32 57; 36 65; 38 69; 40 73; 42 77; 50 93; 56 105; 62 117; 68 129];
for k = 1:numel(sizes)
  for n = [1 3]
    f = figure('Visible', 'off', 'Position', [100 100 560 420]);
    ax = axes(f);
    hold(ax, 'on');
    for j = 1:n
      plot(ax, 1:3, (1:3) + j);
    end
    l = legend(ax, 'Units', 'pixels', 'FontSize', sizes(k));
    title(l, 'T');
    drawnow();
    asserts.isapprox(l.Position(4), heights(k, 1 + (n == 3)), 0, 1e-6);
    close(f);
  end
end
%=============================================================================
