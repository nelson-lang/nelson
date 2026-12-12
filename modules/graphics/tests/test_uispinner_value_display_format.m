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
% A uispinner and a numeric uieditfield show Value as ValueDisplayFormat prints it,
% with the rules of sprintf, and send the full Value for editing, so that the
% display rounding never changes Value. A numeric edit field has no steppers.
%=============================================================================
f = uifigure('Visible', 'off');
s = uispinner(f, 'Value', pi);
list = nelson.graphics.internal.webDisplayList(f);
% default format '%11.4g', without the padding of its width
assert_istrue(contains(list, '"text":"3.142"'));
assert_istrue(contains(list, '"editText":"3.141592653589793"'));
assert_istrue(contains(list, '"hAlign":"right"'));
% a spinner has steppers on the web, a numeric edit field has none
assert_istrue(contains(list, '"style":"spinner"'));
%=============================================================================
s.ValueDisplayFormat = '%.2f m';
assert_istrue(contains(nelson.graphics.internal.webDisplayList(f), '"text":"3.14 m"'));
%=============================================================================
% %d given a non-integer value prints as sprintf prints it
s.ValueDisplayFormat = '%d';
assert_istrue(contains(nelson.graphics.internal.webDisplayList(f), ['"text":"', sprintf('%d', pi), '"']));
s.Value = 12;
assert_istrue(contains(nelson.graphics.internal.webDisplayList(f), '"text":"12"'));
assert_isequal(s.Value, 12);
%=============================================================================
e = uieditfield(f, 'numeric', 'Value', 1234.5678, 'ValueDisplayFormat', '%.1f');
list = nelson.graphics.internal.webDisplayList(f);
assert_istrue(contains(list, '"text":"1234.6"'));
assert_istrue(contains(list, '"editText":"1234.5678"'));
assert_istrue(contains(list, '"style":"numeric"'));
assert_isequal(e.Value, 1234.5678);
delete(f);
%=============================================================================
