%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(sum([1 NaN 3],'omitmissing'), 4);
asserts.isequal(sum([1 NaN 3],'includemissing'), NaN);
asserts.checkerror('sum(ones(2,2),[1 1])', _('Elements of a dimension vector must be unique.'));
asserts.isequal(sum(ones(2,3),'omitnan','double'), [2 2 2]);
asserts.isequal(sum(ones(2,3),'omitnan','native'), [2 2 2]);
asserts.isequal(sum(ones(2,3),2,'omitnan','double'), reshape([3 3], [2 1]));
asserts.checkerror('sum(ones(2,3,4),[2 2])', _('Elements of a dimension vector must be unique.'));
asserts.checkerror('sum(reshape(1:4,[2 2]),[1 Inf])', ...
    _('Dimension argument must be a positive integer scalar or vector of positive integers.'));
asserts.checkerror('sum(reshape(1:4,[2 2]),[1 2^64])', ...
    _('Dimension argument must be a positive integer scalar or vector of positive integers.'));
asserts.isequal(sum(reshape(1:4,[2 2]),[2 1]), 10);
asserts.isequal(sum(sparse([1 2]),'omitmissing'), sparse(3));
%=============================================================================
logicalMatrix = sparse(logical([1 1 0; 1 0 0; 0 0 0]));
columnSums = sum(logicalMatrix, 1, 'native');
rowSums = sum(logicalMatrix, 2, 'native');
allSum = sum(logicalMatrix, 'all', 'native');
asserts.isequal(class(columnSums), 'logical');
asserts.isequal(class(rowSums), 'logical');
asserts.isequal(class(allSum), 'logical');
asserts.istrue(issparse(columnSums));
asserts.istrue(issparse(rowSums));
asserts.istrue(issparse(allSum));
asserts.isequal(double(full(columnSums)), [1 1 0]);
asserts.isequal(double(full(rowSums)), [1; 1; 0]);
asserts.isequal(double(full(allSum)), 1);
asserts.isequal(double(full(sum(sparse(true(1, 256)), 2, 'native'))), 1);
asserts.isequal(full(sum(logicalMatrix, 1)), [2 1 0]);
%=============================================================================
