%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% identity
assert_isequal(makehgtform(), eye(4));
%=============================================================================
% translation
T = makehgtform('translate', [2 3 4]);
assert_isequal(T(1:3, 4)', [2 3 4]);
assert_isequal(T * [0; 0; 0; 1], [2; 3; 4; 1]);
%=============================================================================
% scale (vector and scalar)
assert_isequal(makehgtform('scale', [2 3 4]), diag([2 3 4 1]));
assert_isequal(makehgtform('scale', 5), diag([5 5 5 1]));
%=============================================================================
% rotations (right-handed)
Rz = makehgtform('zrotate', pi / 2);
assert_istrue(norm(Rz * [1; 0; 0; 1] - [0; 1; 0; 1]) < 1e-12);
Rx = makehgtform('xrotate', pi / 2);
assert_istrue(norm(Rx * [0; 1; 0; 1] - [0; 0; 1; 1]) < 1e-12);
Ry = makehgtform('yrotate', pi / 2);
assert_istrue(norm(Ry * [0; 0; 1; 1] - [1; 0; 0; 1]) < 1e-12);
%=============================================================================
% composition is left-to-right matrix product (first listed applied last)
M = makehgtform('translate', [1 0 0], 'scale', [2 2 2]);
assert_isequal(M, makehgtform('translate', [1 0 0]) * makehgtform('scale', [2 2 2]));
assert_istrue(norm(M * [1; 0; 0; 1] - [3; 0; 0; 1]) < 1e-12);
%=============================================================================
% errors
% axisrotate turns about an axis through the origin, right-handed
A = makehgtform('axisrotate', [1 2 3], 0.5);
REF = [0.886326664612489 -0.366907389111444 0.282496037870133 0; ...
  0.401883799999909 0.912558972778838 -0.0756672485191949 0; ...
  -0.230031421537436 0.18059648118459 0.956279486389419 0; 0 0 0 1];
assert_isapprox(A, REF, 1e-12);
assert_isapprox(makehgtform('axisrotate', [2 0 0], 1.2), makehgtform('xrotate', 1.2), 1e-15);
assert_isapprox(makehgtform('axisrotate', [0 0 1], 0.3, 'translate', [1 2 3]), ...
  makehgtform('zrotate', 0.3) * makehgtform('translate', [1 2 3]), 1e-15);
msg = getString(message('Nelson:makehgtform:missingValue', 'axisrotate'));
assert_checkerror('makehgtform(''axisrotate'', [1 0 0])', msg);
assert_checkerror('makehgtform(''axisrotate'', [0 0 0], 1)', getString(message('Nelson:makehgtform:invalidAxis')));
assert_checkerror('makehgtform(''zrotate'')', getString(message('Nelson:makehgtform:missingValue', 'zrotate')));
assert_checkerror('makehgtform(''bogus'', 1)', getString(message('Nelson:makehgtform:unknownTransform', 'bogus')));
assert_checkerror('makehgtform(''translate'', [1 2])', getString(message('Nelson:makehgtform:invalidTranslate')));
%=============================================================================
