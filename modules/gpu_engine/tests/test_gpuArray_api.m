%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Compatibility API: typed and static constructors, random streams, device memory and reset.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
% constructors with a class name before 'gpuArray'
g = zeros(2, 3, 'single', 'gpuArray');
assert_isequal(size(g), [2 3]);
assert_isequal(classUnderlying(g), 'single');
assert_isequal(gather(g), zeros(2, 3, 'single'));
assert_isequal(gather(ones(3, 'single', 'gpuArray')), ones(3, 'single'));
assert_isequal(gather(nan(2, 'single', 'gpuArray')), nan(2, 'single'));
assert_isequal(gather(inf(1, 3, 'single', 'gpuArray')), inf(1, 3, 'single'));
assert_isequal(size(gather(rand(2, 4, 'single', 'gpuArray'))), [2 4]);
assert_isequal(size(gather(randn(3, 'single', 'gpuArray'))), [3 3]);
%=============================================================================
% static forms
assert_isequal(gather(gpuArray.zeros(2, 3)), zeros(2, 3, 'single'));
assert_isequal(gather(gpuArray.ones(2)), ones(2, 'single'));
assert_isequal(gather(gpuArray.eye(3)), eye(3, 'single'));
assert_isequal(classUnderlying(gpuArray.true(2)), 'logical');
assert_isequal(gather(gpuArray.false(2)), false(2));
assert_istrue(all(all(isnan(gather(gpuArray.nan(2))))));
assert_istrue(all(all(isinf(gather(gpuArray.inf(2))))));
assert_isequal(size(gather(gpuArray.rand(2, 5))), [2 5]);
assert_isequal(size(gather(gpuArray.randn(4, 1))), [4 1]);
assert_isequal(gather(gpuArray.linspace(0, 1, 5)), single([0 0.25 0.5 0.75 1]));
assert_isapprox(gather(gpuArray.logspace(0, 2, 3)), single([1 10 100]), 1e-5);
assert_isequal(gather(gpuArray.colon(1, 2, 9)), single([1 3 5 7 9]));
assert_isequal(isgpuarray(gpuArray.linspace(0, 1, 5)), true);
%=============================================================================
% randi and randperm draw on the device
r = gpuArray.randi(6, 1000, 1);
h = gather(r);
assert_isequal(size(h), [1000 1]);
assert_istrue(all(h >= 1 & h <= 6 & h == fix(h)));
assert_isequal(sort(unique(h))', single(1:6));
r = gpuArray.randi([3 5], 50, 2);
h = gather(r);
assert_istrue(all(h(:) >= 3 & h(:) <= 5));
p = gather(gpuArray.randperm(20));
assert_isequal(sort(p), single(1:20));
p = gather(gpuArray.randperm(30, 7));
assert_isequal(size(p), [1 7]);
assert_isequal(numel(unique(p)), 7);
assert_istrue(all(p >= 1 & p <= 30));
%=============================================================================
% the random stream: a seed gives the same numbers, whatever the size of the arrays
gpurng(21);
a = gather(rand(8, 1, 'gpuArray'));
gpurng(21);
b = gather(rand(8, 1, 'gpuArray'));
assert_isequal(a, b);
gpurng(21);
c = gather(rand(2, 4, 'gpuArray'));
assert_isequal(c(:), a);
gpurng(22);
d = gather(rand(8, 1, 'gpuArray'));
assert_isfalse(isequal(a, d));
gpurng(21);
x = gather(randn(100, 1, 'gpuArray'));
gpurng(21);
y = gather(randn(100, 1, 'gpuArray'));
assert_isequal(x, y);
% settings can be saved and restored
s = gpurng;
assert_istrue(isstruct(s) && isfield(s, 'Seed') && isfield(s, 'State'));
u = gather(rand(5, 1, 'gpuArray'));
gpurng(s);
v = gather(rand(5, 1, 'gpuArray'));
assert_isequal(u, v);
gpurng('default');
e = gather(rand(3, 1, 'gpuArray'));
gpurng('default');
f = gather(rand(3, 1, 'gpuArray'));
assert_isequal(e, f);
gpurng('shuffle');
assert_checkerror('gpurng(''loud'')', 'gpurng: a seed, ''default'', ''shuffle'' or settings expected.', 'Nelson:gpuArray:invalidRngSeed');
assert_checkerror('gpurng(1, ''mt19937'')', 'gpurng: ''CounterHash'' expected as generator.', 'Nelson:gpuArray:invalidGenerator');
gpurng('default');
%=============================================================================
% the device: memory, reset, table
d = gpuDevice();
g = gpuArray(rand(512, 'single'));
assert_istrue(d.AllocatedBytes >= 512 * 512 * 4);
h = g + 1;
wait(d);
clear h;
wait(d);
assert_istrue(d.PooledBytes >= 0);
reset(d);
assert_isequal(d.PooledBytes, 0);
assert_isequal(size(gather(g + 1)), [512 512]);
assert_istrue(existsOnGPU(g));
assert_isfalse(existsOnGPU(1));
assert_isfalse(existsOnGPU('text'));
t = gpuDeviceTable();
assert_istrue(istable(t));
assert_isequal(height(t), 1);
assert_isequal(t.Index, 1);
%=============================================================================
