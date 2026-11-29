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
% Hidden figures are drawn by pages nobody sees (display asleep, window hidden):
% their pictures must come back at once, figure after figure.
worst = 0;
for k = 1:30
  t = tic();
  f = figure('Visible', 'off', 'Position', [100 100 320 240]);
  plot(1:10, rand(1, 10));
  drawnow();
  F = getframe(f);
  close(f);
  worst = max(worst, toc(t));
  assert_isequal(size(F.cdata, 3), 3);
  assert_istrue(size(F.cdata, 1) > 0 && size(F.cdata, 2) > 0);
end
assert_istrue(worst < 20);
%=============================================================================
