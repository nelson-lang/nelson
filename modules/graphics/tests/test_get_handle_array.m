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
% get on several handles returns a cell with one row per handle and one column
% per requested name, like the reference.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
l1 = line(ax, [0 1], [0 1], 'Color', [1 0 0]);
l2 = line(ax, [0 1], [1 0], 'Color', [0 0 1], 'LineWidth', 2);
%=============================================================================
R = get(l1, 'Color');
assert_isequal(R, [1 0 0]);
%=============================================================================
R = get([l1 l2], 'Color');
assert_istrue(iscell(R));
assert_isequal(size(R), [2 1]);
assert_isequal(R{1}, [1 0 0]);
assert_isequal(R{2}, [0 0 1]);
%=============================================================================
R = get([l1; l2], 'LineWidth');
assert_isequal(R, {0.5; 2});
%=============================================================================
R = get([l1 l2; l1 l2], 'LineWidth');
assert_isequal(size(R), [4 1]);
%=============================================================================
R = get([l1 l2], {'Color', 'LineWidth'});
assert_isequal(size(R), [2 2]);
assert_isequal(R{2, 1}, [0 0 1]);
assert_isequal(R{1, 2}, 0.5);
assert_isequal(R{2, 2}, 2);
%=============================================================================
R = get(l1, {'Color', 'LineWidth'});
assert_isequal(size(R), [1 2]);
assert_isequal(R{1}, [1 0 0]);
%=============================================================================
R = get([ax l1], 'Type');
assert_isequal(R, {'axes'; 'line'});
%=============================================================================
% the dot reads several objects as a comma-separated list
L = [l1 l2];
assert_isequal([L.LineWidth], [0.5 2]);
C = {L.Color};
assert_isequal(size(C), [1 2]);
assert_isequal(C{2}, [0 0 1]);
E = gobjects(0);
assert_isequal({E.Color}, cell(1, 0));
%=============================================================================
R = get(gobjects(0), 'Color');
assert_isequal(R, []);
%=============================================================================
R = get(gobjects(0), {'Color'});
assert_istrue(iscell(R));
assert_isequal(size(R), [0 1]);
%=============================================================================
failed = false;
try
  get([ax l1], 'NotAProperty');
catch
  failed = true;
end
assert_istrue(failed);
%=============================================================================
delete(f);
%=============================================================================
