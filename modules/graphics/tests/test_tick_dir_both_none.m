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
% TickDir / TickDirection take 'both' and 'none'.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 300 250]);
ax = axes(f);
plot(ax, 1:10);
frames = struct();
for v = {'in', 'out', 'both', 'none'}
  ax.TickDir = v{1};
  assert_isequal(ax.TickDir, v{1});
  assert_isequal(ax.TickDirMode, 'manual');
  frame = getframe(f);
  frames.(v{1}) = frame.cdata;
end
% each direction draws differently
assert_isfalse(isequal(frames.in, frames.none));
assert_isfalse(isequal(frames.in, frames.both));
assert_isfalse(isequal(frames.out, frames.both));
assert_isfalse(isequal(frames.out, frames.none));
assert_istrue(setFails(ax, 'TickDir', 'sideways'));
%=============================================================================
% rulers
for v = {'both', 'none', 'in', 'out'}
  ax.XAxis.TickDirection = v{1};
  assert_isequal(ax.XAxis.TickDirection, v{1});
  ax.YAxis.TickDirection = v{1};
  assert_isequal(ax.YAxis.TickDirection, v{1});
end
delete(f);
%=============================================================================
pa = polaraxes(figure('Visible', 'off'));
pa.TickDir = 'both';
assert_isequal(pa.TickDir, 'both');
pa.TickDir = 'none';
assert_isequal(pa.TickDir, 'none');
delete(ancestor(pa, 'figure'));
%=============================================================================
% the colorbar keeps its own values, AxisLocation stays in/out
f = figure('Visible', 'off');
c = colorbar(axes(f));
c.TickDirection = 'both';
assert_isequal(c.TickDirection, 'both');
assert_istrue(setFails(c, 'AxisLocation', 'both'));
delete(f);
%=============================================================================
function failed = setFails(h, name, value)
  failed = false;
  try
    set(h, name, value);
  catch
    failed = true;
  end
end
%=============================================================================
