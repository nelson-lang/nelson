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
R = reshape([], []);
asserts.isequal(size(R), [0, 0]);
asserts.isequal(size(R, 1), 0);
asserts.isequal(size(R, 2), 0);
asserts.isequal(ndims(R), 2);
asserts.isequal(numel(R), 0);
R = reshape(single(zeros(3, 0)), []);
asserts.isequal(size(R), [0, 0]);
asserts.isequal(class(R), 'single');
R = reshape(sparse(1, 0), []);
asserts.isequal(size(R), [0, 0]);
asserts.istrue(issparse(R));
asserts.checkerror('reshape(1:3, [])', _('Reshape operation cannot change the number of elements in array.'));
%=============================================================================
asserts.isequal(reshape([],0,[]), zeros([0 0], 'double'));
asserts.isequal(reshape([],[],0), zeros([0 0], 'double'));
asserts.isequal(reshape(zeros(0,3),0,[]), zeros([0 0], 'double'));
asserts.isequal(reshape(zeros(0,3),[],0), zeros([0 0], 'double'));
asserts.isequal(reshape(zeros(3,0),[],0), zeros([0 0], 'double'));
asserts.isequal(reshape(zeros(3,0),0,[]), zeros([0 0], 'double'));
asserts.isequal(reshape(zeros(0,3),0,[],7), zeros([0 0 7], 'double'));
asserts.isequal(reshape(zeros(0,3),0,0,[]), zeros([0 0 0], 'double'));
asserts.isequal(reshape(zeros(0,3),0,7,[]), zeros([0 7 0], 'double'));
asserts.isequal(reshape(zeros(0,3),[],0,7), zeros([0 0 7], 'double'));
%=============================================================================
