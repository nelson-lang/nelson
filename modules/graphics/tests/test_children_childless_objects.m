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
% bar, histogram, stem and light have no children: setting Children to an empty
% list is accepted, any other object is refused (same as the reference).
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
hold(ax, 'on');
objects = {bar(ax, [1 2 3]), histogram(ax, [1 2 2 3 3 3]), stem(ax, [1 2 3]), light(ax)};
other = line(ax, 1, 1);
for k = 1:numel(objects)
  o = objects{k};
  assert_isequal(class(o.Children), 'nelson.graphics.GraphicsPlaceholder');
  assert_isequal(size(o.Children), [0 0]);
  o.Children = o.Children;
  o.Children = gobjects(0);
  o.Children = [];
  o.Children = {};
  assert_isequal(size(o.Children), [0 0]);
  assert_checkerror('o.Children = other;', ...
    _('Children can only be set to a reordering of the current children.'), ...
    'Nelson:graphics:invalidChildren');
  assert_checkerror('o.Children = 5;', _('Children must be graphics objects.'), ...
    'Nelson:graphics:invalidChildrenType');
  assert_checkerror('o.Children = ''abc'';', _('Children must be graphics objects.'), ...
    'Nelson:graphics:invalidChildrenType');
end
assert_isequal(other.Parent, ax);
% an axes keeps its children when given an empty cell
assert_checkerror('ax.Children = {};', ...
  _('Children can only be set to a reordering of the current children.'), ...
  'Nelson:graphics:invalidChildren');
delete(f);
%=============================================================================
