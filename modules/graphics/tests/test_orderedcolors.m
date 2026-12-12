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
gem = [0.066 0.443 0.745; 0.866 0.329 0; 0.929 0.694 0.125; 0.521 0.086 0.819; ...
  0.231 0.666 0.196; 0.184 0.745 0.937; 0.819 0.015 0.545];
assert_isequal(orderedcolors('gem'), gem);
assert_isequal(orderedcolors("GEM"), gem);
assert_isequal(orderedcolors('gem12')(1:7, :), gem);
assert_isequal(orderedcolors('gem12')(8:12, :), [1 0.839 0.039; 0.396 0.509 0.992; 1 0.27 0.227; ...
  0 0.639 0.639; 0.796 0.517 0.364]);
assert_isequal(orderedcolors('glow12')(8:12, :), [0.996 0.752 0.298; 0.49 0.662 1; 1 0.478 0.454; ...
  0.121 0.811 0.745; 0.862 0.6 0.423]);
names = {'gem', 'gem12', 'glow', 'glow12', 'sail', 'reef', 'meadow', 'dye', 'earth'};
counts = [7 12 7 12 5 6 7 7 7];
for k = 1:numel(names)
  assert_isequal(size(orderedcolors(names{k})), [counts(k) 3]);
end
assert_isequal(orderedcolors('earth')(end, :), [1 0.819 0.619]);
%=============================================================================
% colororder takes the same palettes
f = figure('Visible', 'off');
ax = axes(f);
colororder(ax, 'gem12');
assert_isequal(ax.ColorOrder, orderedcolors('gem12'));
close(f);
%=============================================================================
msg = _(['Palette name must be ''gem'', ''gem12'', ''glow'', ''glow12'', ''sail'', ''reef'', ', ...
  '''meadow'', ''dye'' or ''earth''.']);
assert_checkerror('orderedcolors(''foo'');', msg, 'Nelson:orderedcolors:invalidName');
assert_checkerror('orderedcolors();', _('Not enough input arguments.'));
%=============================================================================
