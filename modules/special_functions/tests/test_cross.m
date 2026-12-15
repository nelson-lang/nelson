%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('cross'), -1)
asserts.isequal(nargout('cross'), 1)
%=============================================================================
A = [4 -2 1];
B = [1 -1 3];
R = cross(A, B);
REF = [-5 -11 -2];
asserts.isequal(R, REF);
%=============================================================================
% two vectors give a column only when both are columns
asserts.isequal(cross([1; 2; 3], [4; 5; 6]), [-3; 6; -3]);
asserts.isequal(cross([1; 2; 3], [4; 5; 6], 1), [-3; 6; -3]);
asserts.isequal(cross([1 2 3], [4; 5; 6]), [-3 6 -3]);
asserts.isequal(cross([1; 2; 3], [4 5 6]), [-3 6 -3]);
asserts.isequal(cross([1 2 3], [4 5 6], 2), [-3 6 -3]);
asserts.isequal(cross([NaN Inf 1], [Inf 2 -Inf]), [-Inf NaN NaN]);
%=============================================================================
R = cross(reshape([1 2 3], 1, 1, 3), reshape([4 5 6], 1, 1, 3));
asserts.isequal(R, reshape([-3 6 -3], 1, 1, 3));
%=============================================================================
% row-wise and column-wise products give the same bits as the explicit formula
A = reshape(sin(1:3000), 1000, 3);
B = reshape(cos(1:3000) * 7, 1000, 3);
REF = [A(:, 2) .* B(:, 3) - A(:, 3) .* B(:, 2), A(:, 3) .* B(:, 1) - A(:, 1) .* B(:, 3), ...
       A(:, 1) .* B(:, 2) - A(:, 2) .* B(:, 1)];
asserts.isequal(cross(A, B, 2), REF);
asserts.isequal(cross(A, B), REF);
asserts.isequal(cross(A.', B.', 1), REF.');
asserts.isequal(cross(A.', B.'), REF.');
%=============================================================================
A = reshape(sin(1:72), 2, 4, 3, 3);
B = reshape(cos(1:72), 2, 4, 3, 3);
REF = cat(3, A(:, :, 2, :) .* B(:, :, 3, :) - A(:, :, 3, :) .* B(:, :, 2, :), ...
             A(:, :, 3, :) .* B(:, :, 1, :) - A(:, :, 1, :) .* B(:, :, 3, :), ...
             A(:, :, 1, :) .* B(:, :, 2, :) - A(:, :, 2, :) .* B(:, :, 1, :));
asserts.isequal(cross(A, B, 3), REF);
asserts.isequal(cross(A, B), REF);
REF = cat(4, A(:, :, :, 2) .* B(:, :, :, 3) - A(:, :, :, 3) .* B(:, :, :, 2), ...
             A(:, :, :, 3) .* B(:, :, :, 1) - A(:, :, :, 1) .* B(:, :, :, 3), ...
             A(:, :, :, 1) .* B(:, :, :, 2) - A(:, :, :, 2) .* B(:, :, :, 1));
asserts.isequal(cross(A, B, 4), REF);
asserts.isequal(cross(A, B, int8(4)), REF);
%=============================================================================
A = reshape(sin(1:24), 3, 4, 2);
B = reshape(cos(1:24), 3, 4, 2);
REF = cat(1, A(2, :, :) .* B(3, :, :) - A(3, :, :) .* B(2, :, :), ...
             A(3, :, :) .* B(1, :, :) - A(1, :, :) .* B(3, :, :), ...
             A(1, :, :) .* B(2, :, :) - A(2, :, :) .* B(1, :, :));
asserts.isequal(cross(A, B), REF);
asserts.isequal(cross(A, B, 1), REF);
%=============================================================================
% the result keeps the class of the products
M = [8 1 6; 3 5 7; 4 9 2];
R = cross(single(M), M.');
asserts.isequal(class(R), 'single');
asserts.isequal(R, single(cross(M, M.')));
R = cross(single(reshape(1:18, 2, 3, 3)), reshape(18:-1:1, 2, 3, 3), 2);
asserts.isequal(class(R), 'single');
R = cross(uint8(M), uint8(M.'));
asserts.isequal(class(R), 'uint8');
asserts.isequal(R, uint8([14 0 0; 0 20 0; 0 0 26]));
R = cross(int8([100 -50 30]), int8([90 70 -120]));
asserts.isequal(class(R), 'int8');
asserts.isequal(R, int8([0 127 127]));
R = cross(int8(reshape([1 2 3], 1, 1, 3)), reshape([4 5 6], 1, 1, 3));
asserts.isequal(class(R), 'int8');
asserts.isequal(R, int8(reshape([-3 6 -3], 1, 1, 3)));
R = cross([true false true], [true true false]);
asserts.isequal(class(R), 'double');
asserts.isequal(R, [-1 1 1]);
asserts.isequal(cross('abc', 'xyz'), [-23 46 -23]);
asserts.isequal(cross([1 + 2i 3 4i], [2 1 - 1i 5]), [11 - 4i, -5 - 2i, -3 + 1i]);
R = cross(reshape(1:18, 2, 3, 3) + 1i, reshape(18:-1:1, 2, 3, 3) - 2i, 3);
REF = complex(cat(3, -114 * ones(2, 3), 228 * ones(2, 3), -114 * ones(2, 3)), ...
              cat(3, 6 * ones(2, 3), -12 * ones(2, 3), 6 * ones(2, 3)));
asserts.isequal(R, REF);
%=============================================================================
R = cross(sparse(M), sparse(M.'));
asserts.isequal(issparse(R), true);
asserts.isequal(full(R), cross(M, M.'));
R = cross(sparse([1 0; 0 2; 3 0]), sparse([0 1; 2 0; 0 3]), 1);
asserts.isequal(issparse(R), true);
asserts.isequal(full(R), [-6 6; 0 0; 2 -2]);
%=============================================================================
R = cross(int8(zeros(0, 3)), int8(zeros(0, 3)));
asserts.isequal(class(R), 'int8');
asserts.isequal(size(R), [0 3]);
R = cross(single(zeros(3, 0)), zeros(3, 0));
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [3 0]);
asserts.isequal(size(cross(zeros(3, 0, 2), zeros(3, 0, 2))), [3 0 2]);
asserts.isequal(size(cross(zeros(0, 3, 2), zeros(0, 3, 2), 2)), [0 3 2]);
%=============================================================================
msg = _('Not enough input arguments.');
asserts.checkerror('cross([1 2 3])', msg, 'Nelson:narginchk:notEnoughInputs');
msg = _('Too many input arguments.');
asserts.checkerror('cross([1 2 3], [4 5 6], 2, 1)', msg, 'Nelson:narginchk:tooManyInputs');
msg = _('Too many output arguments.');
asserts.checkerror('[R1, R2] = cross([1 2 3], [4 5 6])', msg, 'Nelson:nargoutchk:tooManyOutputs');
%=============================================================================
msg = _('Dimension argument must be a positive integer scalar.');
asserts.checkerror('cross([1 2 3], [4 5 6], [1 2])', msg, 'Nelson:special_functions:invalidDimension');
asserts.checkerror('cross(M, M, ''r'')', msg, 'Nelson:special_functions:invalidDimension');
%=============================================================================
msg = _('Length must 3 in the dimension in which the cross product expected.');
asserts.checkerror('cross([1 2 3], [4 5 6], 1)', msg, 'Nelson:cross:invalidLength');
asserts.checkerror('cross([1 2], [3 4])', msg, 'Nelson:cross:invalidLength');
asserts.checkerror('cross([1 2 3], [4; 5; 6], 2)', msg, 'Nelson:cross:invalidLength');
asserts.checkerror('cross(ones(3, 4), ones(3, 4), 2)', msg, 'Nelson:cross:invalidLength');
asserts.checkerror('cross(ones(4, 3), ones(4, 3), 3)', msg, 'Nelson:cross:invalidLength');
%=============================================================================
msg = _('Same size expected.');
asserts.checkerror('cross(ones(3, 4), ones(4, 3))', msg, 'Nelson:dimagree:sizeExpected');
asserts.checkerror('cross([1 2 3], [1 2 3; 4 5 6])', msg, 'Nelson:dimagree:sizeExpected');
asserts.checkerror('cross([1 2 3], reshape([4 5 6], 1, 1, 3))', msg, 'Nelson:dimagree:sizeExpected');
%=============================================================================
msg = _('At least one dimension of length 3 expected.');
asserts.checkerror('cross(ones(2, 4), ones(2, 4))', msg, 'Nelson:cross:noLength3Dimension');
asserts.checkerror('cross([], [])', msg, 'Nelson:cross:noLength3Dimension');
%=============================================================================
msg = _('Integers can only be combined with integers of the same class, or scalar doubles.');
asserts.checkerror('cross(int8(M), M)', msg, 'Nelson:interpreter:integerClassMismatch');
%=============================================================================
A = [13 14 5 15 15;
  14 10 9 3 8;
  2 2 15 15 13];
B = [4 20 1 17 10;
  11 24 22 19 17;
  23 17 24 19 5];
R = cross(A, B);
REF = [300 122 -114 -228 -181;
  -291 -198 -105 -30 55;
  87 136 101 234 175];
asserts.isequal(R, REF);
%=============================================================================
A = [1 0 0];
B = [0 1 0];
REF = [0 0 1];
R = cross(A, B);
asserts.isequal(R, REF);
%=============================================================================
A = [1 0 0; 0 1 0; 0 0 1];
B = [0 1 0; 0 0 1; 1 0 0];
R = cross(A, B, 2);
REF = [0 0 1;
  1 0 0;
  0 1 0];
asserts.isequal(R, REF);
%=============================================================================
A = [1 0 0; 0 1 0; 0 0 1];
B = [0 1 0; 0 0 1; 1 0 0];
R = cross(A, B, 1);
REF = [0 0 -1
  -1 0 0
  0 -1 0];
asserts.isequal(R, REF);
%=============================================================================
A = [1 2 3; 4 5 6; 7 8 9];
B = [9 8 7; 6 5 4; 3 2 1];
R = cross(A, B);
REF = [-30 -30 -30;
  60 60 60;
  -30 -30 -30];
asserts.isequal(R, REF);
%=============================================================================
A = [1 2 3; 4 5 6; 7 8 9];
B = [9 8 7; 6 5 4; 3 2 1];
R = cross(A, B, 2);
REF = [-10 20 -10;
  -10 20 -10;
  -10 20 -10];
asserts.isequal(R, REF);
%=============================================================================
