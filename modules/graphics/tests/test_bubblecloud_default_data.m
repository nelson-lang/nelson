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
% without labels the bubbles have no text; the data keep the values given
f = figure('Visible', 'off');
b = bubblecloud([5 3 8 1]);
assert_isequal(class(b.LabelData), 'string');
assert_isequal(size(b.LabelData), [1 0]);
assert_isequal(b.GroupData, zeros(1, 0));
assert_isequal(b.SizeVariable, '');
assert_isequal(b.LabelVariable, '');
assert_isequal(b.GroupVariable, '');
texts = findall(f, 'Type', 'text');
shown = arrayfun(@(t) ~isempty(t.String), texts);
assert_istrue(~any(shown));
close(f);
%=============================================================================
f = figure('Visible', 'off');
b = bubblecloud([5 3 8 1], {'a', 'b', 'c', 'd'}, categorical({'x', 'y', 'x', 'y'}));
assert_isequal(b.LabelData, {'a', 'b', 'c', 'd'});
assert_isequal(class(b.GroupData), 'categorical');
assert_isequal(size(b.GroupData), [1 4]);
assert_isequal(char(b.LegendVisible), 'on');
close(f);
%=============================================================================
