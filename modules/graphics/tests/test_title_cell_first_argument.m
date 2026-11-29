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
% A title or a label given as a cell array or a string array, without an axes, has one
% line by element.
%=============================================================================
f = figure('Visible', 'off');
plot([0 1], [0 1]);
t = title({'a', 'b'});
assert_isequal(numel(cellstr(t.String)), 2);
t = title(["s1", "s2", "s3"]);
assert_isequal(numel(cellstr(t.String)), 3);
x = xlabel({'c', 'd'});
assert_isequal(numel(cellstr(x.String)), 2);
y = ylabel({'a', 'b', 'c'});
assert_isequal(numel(cellstr(y.String)), 3);
close(f);
