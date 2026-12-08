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
% bar LabelLocation: 'end-outside' (default) or 'end-inside' (reference values).
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
b = bar(ax, 1:3);
assert_isequal(b.LabelLocation, 'end-outside');
assert_isequal(b.LabelLocationMode, 'auto');
assert_isequal(b.LabelColor, [0 0 0]);
assert_isequal(b.LabelColorMode, 'auto');
b.Labels = b.YData;
assert_isequal(b.LabelLocation, 'end-outside');
b.LabelLocation = 'end-inside';
assert_isequal(b.LabelLocation, 'end-inside');
assert_isequal(b.LabelLocationMode, 'manual');
% automatic label color: white inside the bars
assert_isequal(b.LabelColor, [1 1 1]);
drawnow();
b.LabelLocation = 'end-outside';
assert_isequal(b.LabelColor, [0 0 0]);
% a label color given by the user is kept
b.LabelColor = [1 0 0];
b.LabelLocation = 'end-inside';
assert_isequal(b.LabelColor, [1 0 0]);
assert_istrue(setFails(b, 'LabelLocation', 'center'));
assert_istrue(setFails(b, 'LabelLocation', 'end'));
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
