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
% a new orientation turns the slider: width and height are swapped
uf = uifigure('Visible', 'off');
s = uislider(uf);
s.Orientation = 'vertical';
assert_isequal(s.Position, [100 100 3 150]);
s.Orientation = 'horizontal';
assert_isequal(s.Position, [100 100 150 3]);
s2 = uislider(uf, 'Position', [10 10 200 3], 'Orientation', 'vertical');
assert_isequal(s2.Position, [10 10 3 200]);
s3 = uislider(uf, 'Orientation', 'vertical', 'Position', [10 10 3 80]);
assert_isequal(s3.Position, [10 10 3 80]);
s4 = uislider(uf, 'Position', [10 10 200 3]);
s4.Orientation = 'vertical';
assert_isequal(s4.Position, [10 10 3 200]);
delete(uf);
%=============================================================================
