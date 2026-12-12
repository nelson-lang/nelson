%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% gpuArray of a double array single precision cannot hold exactly: warning once, silent or error.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
before = nelson.gpu.internal.doublePolicy('warn');
%=============================================================================
% values that single precision holds exactly never warn
lastwarn('');
g = gpuArray([1 2 3 0.5 -4096 1e6]);
[msg, id] = lastwarn();
assert_isequal(id, '');
g = gpuArray(single([0.1 0.2]));
[msg, id] = lastwarn();
assert_isequal(id, '');
g = gpuArray(int8([1 2 3]));
[msg, id] = lastwarn();
assert_isequal(id, '');
%=============================================================================
% an inexact double warns, once
nelson.gpu.internal.doublePolicy('warn');
lastwarn('');
g = gpuArray([0.1 0.2]);
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:gpuArray:doubleToSingle');
lastwarn('');
g = gpuArray([0.3 0.7]);
[msg, id] = lastwarn();
assert_isequal(id, '');
% setting a policy arms the warning again
nelson.gpu.internal.doublePolicy('warn');
g = gpuArray(pi);
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:gpuArray:doubleToSingle');
% complex values count too
nelson.gpu.internal.doublePolicy('warn');
lastwarn('');
g = gpuArray([0.1 + 0.2i]);
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:gpuArray:doubleToSingle');
%=============================================================================
% silent
nelson.gpu.internal.doublePolicy('silent');
lastwarn('');
g = gpuArray([0.1 0.2]);
[msg, id] = lastwarn();
assert_isequal(id, '');
%=============================================================================
% error
nelson.gpu.internal.doublePolicy('error');
assert_checkerror('g = gpuArray([0.1 0.2]);', 'gpuArray: double values are stored in single precision on the device (about 7 digits). Convert with single() to silence this warning.', 'Nelson:gpuArray:doubleToSingle');
g = gpuArray(single([0.1 0.2]));
assert_isequal(class(gather(g)), 'single');
%=============================================================================
% a double scalar combined with a device array is not a conversion by the user
nelson.gpu.internal.doublePolicy('warn');
lastwarn('');
g = gpuArray(single([1 2 3]));
r = g * 0.1 + 0.3;
[msg, id] = lastwarn();
assert_isequal(id, '');
%=============================================================================
assert_checkerror('nelson.gpu.internal.doublePolicy(''loud'')', ...
  'Invalid policy: ''warn'', ''silent'' or ''error'' expected.', 'Nelson:gpuArray:invalidDoublePolicy');
%=============================================================================
nelson.gpu.internal.doublePolicy(before);
%=============================================================================
