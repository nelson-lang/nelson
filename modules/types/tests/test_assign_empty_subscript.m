%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% an empty subscript selects nothing, also with several subscripts
A = magic(3);
B = A;
B([1 2], []) = A([1 2], []);
asserts.isequal(B, A);
e = [];
B([1 2], []) = e;
asserts.isequal(B, A);
B([], []) = e;
asserts.isequal(B, A);
B(:, 2) = [];
asserts.isequal(B, A(:, [1 3]));
asserts.checkerror('B = magic(3); B([1 2], [1 2]) = [];', _('Statement A(...) = [] can only contain one non-colon index.'));
%=============================================================================
% a literal [] deletes: only one subscript other than ':' is accepted, even an empty one
msg = _('Statement A(...) = [] can only contain one non-colon index.');
asserts.checkerror('B = magic(3); B(1, []) = [];', msg);
asserts.checkerror('B = magic(3); B(3, zeros(1, 0)) = [];', msg);
asserts.checkerror('B = magic(3); B(1, [], 1) = [];', msg);
asserts.checkerror('B = magic(3); B(:, [], 1) = [];', msg);
asserts.checkerror('B = magic(3); B(1, false(1, 3)) = [];', msg);
asserts.checkerror('B = magic(3); B(1, []) = ([]);', msg);
asserts.checkerror('B = magic(3); B(1, []) = [[]];', msg);
asserts.checkerror('B = ''abc''; B(1, []) = '''';', msg);
asserts.checkerror('B = {1, 2; 3, 4}; B(1, []) = [];', msg);
asserts.checkerror('x = {1, []}; B = magic(3); B(x{:}) = [];', msg);
asserts.checkerror('s.a = magic(3); s.a(1, []) = [];', msg);
asserts.checkerror('s.a = magic(3); s.a(end, []) = [];', msg);
asserts.checkerror('c = {magic(3)}; c{1}(1, []) = [];', msg);
%=============================================================================
% ':' with one empty subscript, or an empty array: nothing is deleted
B = A;
B(:, []) = [];
B([], :) = [];
asserts.isequal(B, A);
B = zeros(0, 3);
B(1, []) = [];
asserts.isequal(B, zeros(0, 3));
%=============================================================================
% an empty value that is not a literal changes nothing
B = A;
B(1, []) = e;
B(1, false(1, 3)) = e;
B(1, []) = zeros(0, 0);
asserts.isequal(B, A);
s = struct('a', A);
s.a(1, []) = e;
s.a(end, []) = e;
asserts.isequal(s.a, A);
c = {A};
c{1}(1, []) = e;
asserts.isequal(c{1}, A);
%=============================================================================
% only a literal [] deletes: another empty value does not fit the selected elements
msg = _('Size mismatch in assignment A(I1,I2,...,In) = B.');
asserts.checkerror('e = []; B = magic(3); B(1, :) = e;', msg);
asserts.checkerror('e = []; B = magic(3); B(:, 1) = e;', msg);
asserts.checkerror('e = []; B = magic(3); B(:, :) = e;', msg);
asserts.checkerror('e = []; B = magic(3); B(1, 1) = e;', msg);
asserts.checkerror('e = []; B = magic(3); B(:) = e;', msg);
asserts.checkerror('e = []; B = 1:5; B(2) = e;', msg);
asserts.checkerror('B = 1:5; B(2) = zeros(0, 0);', msg);
asserts.checkerror('B = 1:5; x = {[]}; B(2) = x{1};', msg);
asserts.checkerror('e = ''''; B = ''abc''; B(2) = e;', msg);
asserts.checkerror('e = []; B = {1, 2, 3}; B(2) = e;', msg);
asserts.checkerror('e = []; B = struct(''a'', {1, 2, 3}); B(2) = e;', msg);
asserts.checkerror('e = []; B = sparse(magic(3)); B(1, :) = e;', msg);
asserts.checkerror('e = []; s.a = 1:5; s.a(2) = e;', msg);
asserts.checkerror('e = []; c = {1:5}; c{1}(2) = e;', msg);
asserts.checkerror('f = @(v) subsasgn_value(1:5, 2, v); f([]);', msg);
%=============================================================================
% the same statements with a literal [] delete
B = magic(3);
B(1, :) = [];
asserts.isequal(B, A(2:3, :));
B = 1:5;
B(2) = [];
asserts.isequal(B, [1 3 4 5]);
s.a = 1:5;
s.a(2) = [];
asserts.isequal(s.a, [1 3 4 5]);
%=============================================================================
% nothing is selected: the array keeps its shape
B = magic(3);
B([]) = e;
B(false(3)) = e;
asserts.isequal(B, A);
B = zeros(0, 3);
B(:) = e;
B(:, 1) = e;
asserts.isequal(B, zeros(0, 3));
%=============================================================================
% a direct call of subsasgn deletes
B = subsasgn(1:5, struct('type', '()', 'subs', {{2}}), e);
asserts.isequal(B, [1 3 4 5]);
%=============================================================================
e = [];
asserts.isfalse(builtin('_isEmptySqrBrktLiteral', []));
asserts.isfalse(builtin('_isEmptySqrBrktLiteral', e));
%=============================================================================
function R = subsasgn_value(R, i, v)
  R(i) = v;
end
%=============================================================================
% a written '' deletes like []
A = [1 2 3];
A(2) = '';
asserts.isequal(A, [1 3]);
A = magic(3);
A(:, 2) = '';
asserts.isequal(size(A), [3 2]);
A = {1, 2, 3};
A(2) = '';
asserts.isequal(A, {1, 3});
A = struct('a', {1, 2, 3});
A(2) = '';
asserts.isequal([A.a], [1 3]);
A = int8([1 2 3]);
A(2) = '';
asserts.isequal(A, int8([1 3]));
%-----------------------------------------------------------------------------
% a variable that contains '' does not delete
e = '';
A = [1 2 3];
asserts.checkerror('A(2) = e;', _('Size mismatch in assignment A(I1,I2,...,In) = B.'));
asserts.isequal(A, [1 2 3]);
%-----------------------------------------------------------------------------
% '' is a text for a string array
A = ["a" "b" "c"];
A(2) = '';
asserts.isequal(A, ["a" "" "c"]);
A(3) = e;
asserts.isequal(A, ["a" "" ""]);
A = ["a" "b"; "c" "d"];
A(1, 2) = '';
asserts.isequal(A, ["a" ""; "c" "d"]);
A(2, :) = '';
asserts.isequal(A, ["a" ""; "" ""]);
A(1, :) = e;
asserts.isequal(A, ["" ""; "" ""]);
asserts.checkerror('A(1, 2) = [];', _('Statement A(...) = [] can only contain one non-colon index.'));
A = strings(0, 0);
A(1, 2) = e;
asserts.isequal(size(A), [1 2]);
%=============================================================================
