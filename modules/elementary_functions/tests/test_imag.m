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
asserts.isequal(nargin('imag'), -1);
asserts.isequal(nargout('imag'), 1);
%=============================================================================
asserts.isequal(imag([1 + 2i, 3 - 4i]), [2 -4]);
asserts.isequal(imag([1 2 3]), [0 0 0]);
asserts.isequal(imag(logical([0 1; 1 0])), zeros(2, 2));
asserts.isequal(imag('Ab'), [0 0]);
asserts.isequal(imag(single([1 2])), single([0 0]));
asserts.isequal(imag(int8([-3 4])), int8([0 0]));
%=============================================================================
Z = complex([1 2], [3 4]);
asserts.isequal(imag(Z), [3 4]);
%=============================================================================
