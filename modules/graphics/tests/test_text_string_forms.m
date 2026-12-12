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
% the String of a text keeps the form it was given: character matrix, cell column
f = figure('Visible', 'off');
ax = axes(f);
t = text(ax, 1, 1, 'a');
t.String = ['ab'; 'cd'];
asserts.isequal(t.String, ['ab'; 'cd']);
t.String = [1 2];
asserts.isequal(t.String, ['1'; '2']);
t.String = [1; 2];
asserts.isequal(t.String, ['1'; '2']);
t.String = [1.5 22];
asserts.isequal(t.String, ['1.5'; '22 ']);
t.String = int8([1 2]);
asserts.isequal(t.String, ['1'; '2']);
t.String = [pi 1e6 1e-7];
asserts.isequal(t.String, ['3.14159'; '1e+06  '; '1e-07  ']);
t.String = 5;
asserts.isequal(t.String, '5');
%=============================================================================
% a matrix of numbers leaves no text
t.String = [1 2; 3 4];
asserts.isequal(t.String, '');
asserts.isequal(size(t.String), [0 0]);
%=============================================================================
t.String = {'a'; 'bcd'};
asserts.isequal(t.String, {'a'; 'bcd'});
t.String = {'a', 'b'};
asserts.isequal(t.String, {'a'; 'b'});
t.String = string({'a', 'b'});
asserts.isequal(t.String, {'a'; 'b'});
t.String = "x";
asserts.isequal(t.String, 'x');
%=============================================================================
xl = xlabel(ax, [1 2]);
asserts.isequal(xl.String, ['1'; '2']);
close(f);
%=============================================================================
