%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
addpath([modulepath('interpreter', 'tests'), '/arguments']);
global arguments_default_eval_count
arguments_default_eval_count = 0;

% Loading and creating the handle must preserve the default expression.
handle = str2func('arguments_edge_default_eval');
asserts.isequal(arguments_default_eval_count, 0);

% Supplying the argument skips its default expression.
asserts.isequal(handle(17), 17);
asserts.isequal(arguments_default_eval_count, 0);

% Omitting the argument evaluates the expression once, at call time.
asserts.isequal(handle(), 1);
asserts.isequal(arguments_default_eval_count, 1);

rmpath([modulepath('interpreter', 'tests'), '/arguments']);
clear global arguments_default_eval_count
