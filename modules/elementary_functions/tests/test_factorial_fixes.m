%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% single results are the correctly rounded factorials (the running product accumulates in double)
asserts.isequal(factorial(single(34)), single(factorial(34)));
asserts.checkerror('factorial(''a'')', _('Input must be numeric.'));
asserts.checkerror('factorial(true)', _('Input must be numeric.'));
asserts.isequal(factorial(single(33)), single(factorial(33)));
asserts.isequal(factorial(single([0 1 2 10 20 30])), single(factorial([0 1 2 10 20 30])));
asserts.isequal(factorial(sparse([1 2 3])), sparse([1 2 6]));
asserts.isequal(factorial(single(25)), single(factorial(25)));
asserts.isequal(factorial(single(15)), single(factorial(15)));
asserts.isequal(factorial(sparse(5)), sparse(120));
asserts.isequal(factorial(sparse([0 1])), sparse([1 1]));
asserts.isequal(factorial(sparse(zeros(2,2))), sparse(reshape([1 1 1 1], [2 2])));
%=============================================================================
