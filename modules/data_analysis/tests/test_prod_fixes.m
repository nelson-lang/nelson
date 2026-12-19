%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(prod([1 NaN 3],'omitmissing'), 3);
asserts.isequal(prod([1 NaN 3],'includemissing'), NaN);
asserts.isequal(prod(ones(2,3),'omitnan','double'), [1 1 1]);
asserts.checkerror('prod(reshape(1:4,[2 2]),[1 Inf])', ...
    _('Dimension argument must be a positive integer scalar or vector of positive integers.'));
asserts.checkerror('prod(reshape(1:4,[2 2]),[1 2^64])', ...
    _('Dimension argument must be a positive integer scalar or vector of positive integers.'));
asserts.isequal(prod(reshape(1:4,[2 2]),[2 1]), 24);
%=============================================================================
