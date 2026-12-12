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
% Children lists the visible handles only: reordering them keeps the hidden
% children, after the others and in their own order (same orders as the reference).
f = figure('Visible', 'off');
ax = axes(f);
for k = 1:3
  line(ax, [0 1], [k k], 'Tag', sprintf('L%d', k));
end
h = line(ax, [0 1], [9 9], 'Tag', 'H', 'HandleVisibility', 'off');
line(ax, [0 1], [4 4], 'Tag', 'L4');
assert_isequal(childTags(ax), {'L4', 'H', 'L3', 'L2', 'L1'});
ch = ax.Children;
set(ax, 'Children', ch(end:-1:1));
assert_istrue(isgraphics(h));
assert_isequal(childTags(ax), {'L1', 'L2', 'L3', 'L4', 'H'});
% every child given, hidden ones included: that order exactly
ch = allchild(ax);
set(ax, 'Children', ch([2 1 3 4 5]));
assert_isequal(childTags(ax), {'L2', 'L1', 'L3', 'L4', 'H'});
% two hidden children keep their own order
line(ax, [0 1], [8 8], 'Tag', 'H2', 'HandleVisibility', 'off');
ch = ax.Children;
set(ax, 'Children', ch(end:-1:1));
assert_isequal(childTags(ax), {'L4', 'L3', 'L1', 'L2', 'H2', 'H'});
% gobjects(0) still clears every child
ax.Children = gobjects(0);
assert_istrue(isempty(allchild(ax)));
assert_isfalse(isgraphics(h));
%=============================================================================
% the same for the children of a figure
f2 = figure('Visible', 'off');
p1 = uipanel(f2, 'Tag', 'P1');
p2 = uipanel(f2, 'Tag', 'P2', 'HandleVisibility', 'off');
p3 = uipanel(f2, 'Tag', 'P3');
ch = f2.Children;
set(f2, 'Children', flipud(ch));
assert_istrue(isgraphics(p2));
tags = childTags(f2);
assert_isequal(tags(1:3), {'P1', 'P3', 'P2'});
% then the hidden default menus, highest Position first
assert_isequal(tags(4:end), {'figMenuHelp', 'figMenuTools', 'figMenuInsert', 'figMenuView', ...
  'figMenuEdit', 'figMenuFile'});
close([f, f2]);
%=============================================================================
% the title of an axes is not one of its children: a list without it does not keep it
f = figure('Visible', 'off');
ax = axes(f);
line(ax, 1:3, 1:3);
title(ax, 'T');
ax.Children = ax.Children;
p = [tempname(), '.fig'];
savefig(f, p);
f2 = openfig(p, 'invisible');
ax2 = findobj(f2, 'Type', 'axes');
assert_isequal(ax2.Title.String, 'T');
assert_isequal(numel(allchild(ax2)), 1);
close([f, f2]);
delete(p);
%=============================================================================
function tags = childTags(parent)
  tags = get(allchild(parent), 'Tag')';
  if ischar(tags)
    tags = {tags};
  end
end
%=============================================================================
