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
% a chained assignment through a read-only handle property (ax.YAxis.Color = ...)
% does not write the unchanged handle back.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
ax.YAxis.Color = [1 0 0];
assert_isequal(ax.YAxis.Color, [1 0 0]);
ax.XAxis.Color = [0 1 0];
assert_isequal(ax.XAxis.Color, [0 1 0]);
ax.YAxis.Label.String = 'Y';
assert_isequal(ax.YLabel.String, 'Y');
ax.XAxis.TickDirection = 'out';
assert_isequal(ax.XAxis.TickDirection, 'out');
% YAxis itself is read-only, XAxis and ZAxis take their own value
assert_istrue(setFails(ax, 'YAxis', ax.YAxis));
assert_isfalse(setFails(ax, 'XAxis', ax.XAxis));
assert_isfalse(setFails(ax, 'ZAxis', ax.ZAxis));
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
