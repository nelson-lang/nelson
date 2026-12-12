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
% A drop-down without items has no value: Value is {} and ValueIndex is [].
% Its Placeholder reaches the web display list.
%=============================================================================
f = uifigure('Visible', 'off');
d = uidropdown(f, 'Items', {}, 'Placeholder', 'Pick one');
assert_isequal(class(d.Value), 'cell');
assert_isequal(size(d.Value), [0 0]);
assert_isequal(d.ValueIndex, []);
assert_isequal(char(d.Placeholder), 'Pick one');
assert_istrue(contains(nelson.graphics.internal.webDisplayList(f), 'Pick one'));
%=============================================================================
d.Items = {'a', 'b'};
assert_isequal(d.Value, 'a');
assert_isequal(d.ValueIndex, 1);
d.ValueIndex = 2;
assert_isequal(d.Value, 'b');
assert_checkerror('d.Value = {};', _('''Value'' must be an element of ''Items'' or ''ItemsData''.'));
%=============================================================================
d.Items = {};
assert_isequal(size(d.Value), [0 0]);
assert_isequal(d.ValueIndex, []);
%=============================================================================
e = uieditfield(f, 'Placeholder', 'Name');
assert_istrue(contains(nelson.graphics.internal.webDisplayList(f), '"placeholder":"Name"'));
e.Placeholder = '';
assert_isfalse(contains(nelson.graphics.internal.webDisplayList(f), '"placeholder":"Name"'));
%=============================================================================
d2 = uidropdown(f);
assert_isequal(d2.ValueIndex, 1);
assert_isequal(d2.Value, 'Option 1');
delete(f);
%=============================================================================
