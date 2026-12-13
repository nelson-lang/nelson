%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% complex number of points: the real part is used when the floored imaginary part is zero
R = linspace(1, 2, complex(3, 0));
asserts.isequal(R, [1 1.5 2]);
asserts.istrue(isreal(R));
asserts.isequal(class(R), 'double');
%=============================================================================
asserts.isequal(linspace(1, 2, complex(3, -0)), [1 1.5 2]);
asserts.isequal(linspace(1, 2, complex(3, 0.5)), [1 1.5 2]);
asserts.isequal(linspace(1, 2, complex(3.7, 1e-300)), [1 1.5 2]);
asserts.isequal(linspace(1, 2, complex(single(3), single(0.5))), [1 1.5 2]);
asserts.isequal(linspace(1, 2, complex(single(3), 0)), [1 1.5 2]);
%=============================================================================
R = linspace(single(1), 2, complex(3, 0));
asserts.isequal(R, single([1 1.5 2]));
asserts.istrue(isreal(R));
%=============================================================================
R = linspace(1, 2, complex(1, 0));
asserts.isequal(R, 2);
asserts.istrue(isreal(R));
%=============================================================================
asserts.isequal(linspace(1, 2, complex(0, 0)), zeros(1, 0));
asserts.isequal(linspace(1, 2, complex(0.5, 0.5)), zeros(1, 0));
asserts.isequal(linspace(1, 2, complex(-Inf, 0)), zeros(1, 0));
asserts.isequal(linspace(1, 2, complex(-Inf, 0.5)), zeros(1, 0));
%=============================================================================
asserts.isequal(linspace(1, 2, complex(NaN, 0)), NaN);
asserts.isequal(linspace(1, 2, complex(NaN, 0.5)), NaN);
asserts.isequal(linspace(single(1), 2, complex(NaN, 0)), single(NaN));
%=============================================================================
msg = _('Third argument should be an integer value.');
asserts.checkerror('linspace(1, 2, complex(3, 1))', msg);
asserts.checkerror('linspace(1, 2, complex(3, -0.5))', msg);
asserts.checkerror('linspace(1, 2, complex(3, -1e-300))', msg);
asserts.checkerror('linspace(1, 2, complex(3, NaN))', msg);
asserts.checkerror('linspace(1, 2, complex(NaN, 1))', msg);
asserts.checkerror('linspace(1, 2, complex(single(3), 2))', msg);
asserts.checkerror('linspace(1, 2, complex(Inf, 0))', _('Requested array exceeds the maximum possible variable size.'));
%=============================================================================
% sparse, integer, logical and char numbers of points
R = linspace(1, 2, sparse(3));
asserts.isequal(R, [1 1.5 2]);
asserts.isfalse(issparse(R));
asserts.isequal(linspace(1, 2, sparse(complex(3, 0.5))), [1 1.5 2]);
asserts.isequal(linspace(1, 2, int8(3)), [1 1.5 2]);
asserts.isequal(linspace(1, 2, uint64(3)), [1 1.5 2]);
asserts.isequal(linspace(1, 2, int8(-3)), zeros(1, 0));
asserts.isequal(linspace(1, 2, true), 2);
asserts.isequal(size(linspace(1, 2, 'a')), [1 97]);
%=============================================================================
