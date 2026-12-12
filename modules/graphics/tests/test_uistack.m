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
% orders seen in the reference for the same moves
f = figure('Visible', 'off');
ax = axes(f);
h = gobjects(1, 5);
for k = 1:5
  h(k) = line(ax, [0 1], [k k], 'Tag', sprintf('L%d', k));
end
tags = @() strjoin(get(ax.Children, 'Tag')', ',');
assert_isequal(tags(), 'L5,L4,L3,L2,L1');
uistack(h(1), 'top');
assert_isequal(tags(), 'L1,L5,L4,L3,L2');
uistack(h(1), 'bottom');
assert_isequal(tags(), 'L5,L4,L3,L2,L1');
uistack(h(3), 'up');
assert_isequal(tags(), 'L5,L3,L4,L2,L1');
uistack(h(3), 'down', 2);
assert_isequal(tags(), 'L5,L4,L2,L3,L1');
uistack(h(5), 'down', 10);
assert_isequal(tags(), 'L4,L2,L3,L1,L5');
uistack([h(2) h(4)], 'top');
assert_isequal(tags(), 'L2,L4,L3,L1,L5');
uistack([h(2) h(4)], 'bottom');
assert_isequal(tags(), 'L3,L1,L5,L2,L4');
uistack([h(1) h(5)], 'up', 1);
assert_isequal(tags(), 'L1,L5,L3,L2,L4');
uistack(h(2), 'up');
assert_isequal(tags(), 'L1,L5,L2,L3,L4');
uistack(h(2));
assert_isequal(tags(), 'L1,L2,L5,L3,L4');
uistack(h(2), 'up', -1);
assert_isequal(tags(), 'L1,L2,L5,L3,L4');
r = uistack(h(1), 'top');
assert_isequal(numel(r), 5);
%=============================================================================
% a hidden child moves too, and the others keep it
hh = line(ax, [0 1], [9 9], 'Tag', 'H', 'HandleVisibility', 'off');
uistack(h(1), 'top');
assert_isequal(strjoin(get(allchild(ax), 'Tag')', ','), 'L1,H,L2,L5,L3,L4');
uistack(hh, 'bottom');
assert_isequal(strjoin(get(allchild(ax), 'Tag')', ','), 'L1,L2,L5,L3,L4,H');
%=============================================================================
assert_checkerror('uistack(h(2), ''foo'');', ...
  _('Stacking location must be ''up'', ''down'', ''top'' or ''bottom''.'), 'Nelson:uistack:invalidOption');
assert_checkerror('uistack(h(2), ''up'', 1.5);', _('Number of steps must be an integer.'), ...
  'Nelson:uistack:invalidSteps');
assert_checkerror('uistack(5, ''up'');', _('Invalid object specified for uistack.'), 'Nelson:uistack:invalidHandle');
l2 = line(axes(figure('Visible', 'off')), 1, 1);
assert_checkerror('uistack([h(1) l2], ''top'');', _('Objects must have the same parent.'), 'Nelson:uistack:sameParent');
close all
%=============================================================================
