%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% parallel.gpu.WGSLKernel: a compute kernel written in WGSL, run on gpuArray arguments.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
nl = newline;
src = ['@group(0) @binding(0) var<storage, read> x : array<f32>;' nl ...
  '@group(0) @binding(1) var<storage, read_write> y : array<f32>;' nl ...
  '@group(0) @binding(2) var<storage, read> factor : array<f32>;' nl ...
  '@compute @workgroup_size(64)' nl ...
  'fn scale(@builtin(global_invocation_id) gid : vec3<u32>) {' nl ...
  '  let i = gid.x;' nl ...
  '  if (i < arrayLength(&x)) { y[i] = x[i] * factor[0] + y[i]; }' nl ...
  '}' nl];
k = parallel.gpu.WGSLKernel(src, 'scale');
assert_isequal(k.ThreadBlockSize, [64 1 1]);
assert_isequal(k.EntryPoint, 'scale');
assert_isequal(class(k), 'parallel.gpu.WGSLKernel');
assert_isequal(k.NumRHSArguments, 3);
assert_isequal(k.MaxNumLHSArguments, 1);
assert_isequal(k.ArgumentTypes, {'in single vector', 'inout single vector', 'in single vector'});
d = gpuDevice();
assert_isequal(k.MaxThreadsPerBlock, d.MaxThreadsPerBlock);
assert_istrue(k.MaxThreadsPerBlock >= 256);
assert_isequal(k.GridSize, []);
%=============================================================================
% the output is a copy of its argument: the arguments are not modified
x = gpuArray(single(1:100));
y = gpuArray(ones(1, 100, 'single'));
r = feval(k, x, y, 3);
assert_istrue(isgpuarray(r));
assert_isequal(gather(r), single(3 * (1:100) + 1));
assert_isequal(gather(y), ones(1, 100, 'single'));
% a host array and a host scalar are uploaded
r = feval(k, single(1:10), single(zeros(1, 10)), 2);
assert_isequal(gather(r), single(2 * (1:10)));
% the grid: one thread per element by default, a grid set by the user
k.GridSize = 1;
r = feval(k, x, y, 3);
h = gather(r);
assert_isequal(h(1:64), single(3 * (1:64) + 1));
assert_isequal(h(65:100), ones(1, 36, 'single'));
k.GridSize = 2;
assert_isequal(k.GridSize, [2 1 1]);
r = feval(k, x, y, 3);
assert_isequal(gather(r), single(3 * (1:100) + 1));
k.GridSize = [];
% a larger array
n = 1e6;
big = gpuArray(single(1:n));
r = feval(k, big, gpuArray(zeros(1, n, 'single')), 0.5);
assert_isapprox(gather(r(1:5)), single(0.5 * (1:5)), 1e-6);
assert_isapprox(gather(r(end)), single(0.5 * n), 1e-6);
%=============================================================================
% two outputs, a two-dimensional workgroup
src2 = ['@group(0) @binding(0) var<storage, read_write> a : array<f32>;' nl ...
  '@group(0) @binding(1) var<storage, read_write> b : array<f32>;' nl ...
  '@compute @workgroup_size(8, 4)' nl ...
  'fn swapadd(@builtin(global_invocation_id) gid : vec3<u32>) {' nl ...
  '  let i = gid.x + gid.y * 8u;' nl ...
  '  if (i < arrayLength(&a)) { let t = a[i]; a[i] = b[i] + 1.0; b[i] = t; }' nl ...
  '}' nl];
k2 = parallel.gpu.WGSLKernel(src2, 'swapadd');
assert_isequal(k2.ThreadBlockSize, [8 4 1]);
assert_isequal(k2.MaxNumLHSArguments, 2);
assert_isequal(k2.ArgumentTypes, {'inout single vector', 'inout single vector'});
[p, q] = feval(k2, gpuArray(single(1:32)), gpuArray(single(101:132)));
assert_isequal(gather(p), single(102:133));
assert_isequal(gather(q), single(1:32));
p1 = feval(k2, gpuArray(single(1:32)), gpuArray(single(101:132)));
assert_isequal(gather(p1), single(102:133));
%=============================================================================
% errors that say what is wrong
assert_istrue(contains(string(tryMessage('parallel.gpu.WGSLKernel(''fn broken( {'', ''broken'')')), 'does not compile'));
assert_checkerror('feval(k, x, y)', 'WGSLKernel: the kernel declares 3 storage bindings numbered from 0 and 2 arguments were given.', 'Nelson:WGSLKernel:argumentCount');
assert_checkerror('[a, b] = feval(k, x, y, 2)', 'WGSLKernel: 2 outputs requested, the kernel returns 1.', 'Nelson:WGSLKernel:tooManyOutputs');
assert_checkerror('k.GridSize = [0 1 1]', 'WGSLKernel: GridSize must hold one to three positive integers.', 'Nelson:WGSLKernel:invalidGridSize');
assert_checkerror('parallel.gpu.WGSLKernel(1, ''scale'')', 'WGSLKernel: the source and the entry point must be text.', 'Nelson:WGSLKernel:invalidArgument');
srcRead = ['@group(0) @binding(0) var<storage, read> x : array<f32>;' nl ...
  '@compute @workgroup_size(1)' nl ...
  'fn nop(@builtin(global_invocation_id) gid : vec3<u32>) { let t = x[0]; }' nl];
assert_checkerror('parallel.gpu.WGSLKernel(srcRead, ''nop'')', 'WGSLKernel: the kernel has no storage binding declared read_write to return.', 'Nelson:WGSLKernel:noOutput');
srcOverride = strrep(src, '@workgroup_size(64)', '@workgroup_size(wg)');
message = '';
try
  parallel.gpu.WGSLKernel(srcOverride, 'scale');
catch e
  message = e.message;
end
assert_istrue(contains(string(message), 'does not compile'));
assert_checkerror('feval(k, gpuArray(single(1:3) + 1i), y, 2)', 'WGSLKernel: argument 1 must be real and stored as single precision values.', 'Nelson:WGSLKernel:unsupportedClass');
%=============================================================================
% ThreadBlockSize can be changed: the @workgroup_size of the entry point is rewritten
k3 = parallel.gpu.WGSLKernel(src, 'scale');
k3.ThreadBlockSize = 32;
assert_isequal(k3.ThreadBlockSize, [32 1 1]);
r = feval(k3, x, y, 3);
assert_isequal(gather(r), single(3 * (1:100) + 1));
k3.GridSize = 1;
h = gather(feval(k3, x, y, 3));
assert_isequal(h(1:32), single(3 * (1:32) + 1));
assert_isequal(h(33:100), ones(1, 68, 'single'));
k3.GridSize = [];
k3.ThreadBlockSize = [64 1 1];
assert_isequal(gather(feval(k3, x, y, 3)), single(3 * (1:100) + 1));
assert_checkerror('k3.ThreadBlockSize = [0 1]', 'WGSLKernel: ThreadBlockSize must hold one to three positive integers.', 'Nelson:WGSLKernel:invalidThreadBlockSize');
tooLarge = k3.MaxThreadsPerBlock * 2;
assert_checkerror('k3.ThreadBlockSize = tooLarge', sprintf('WGSLKernel: ThreadBlockSize exceeds the device limits (%d threads, [%d %d %d]).', d.MaxThreadsPerBlock, d.MaxThreadBlockSize(1), d.MaxThreadBlockSize(2), d.MaxThreadBlockSize(3)), 'Nelson:WGSLKernel:threadBlockTooLarge');
%=============================================================================
% the entry point may be left out when the source has only one; the source may be a .wgsl file
k4 = parallel.gpu.WGSLKernel(src);
assert_isequal(k4.EntryPoint, 'scale');
assert_checkerror('parallel.gpu.WGSLKernel([src, src2])', 'WGSLKernel: the source has 2 compute entry points; give the one to run.', 'Nelson:WGSLKernel:entryPointExpected');
filename = [tempname(), '.wgsl'];
fid = fopen(filename, 'wt');
fprintf(fid, '%s', src);
fclose(fid);
k5 = parallel.gpu.WGSLKernel(filename, 'scale');
assert_isequal(gather(feval(k5, x, y, 3)), single(3 * (1:100) + 1));
delete(filename);
%=============================================================================
function message = tryMessage(code)
  message = '';
  try
    eval(code);
  catch e
    message = e.message;
  end
end
%=============================================================================
% constants: uniform bindings given by setConstantMemory
src = [ ...
  'struct Coefficients { scale : f32, offset : f32, count : u32, pad : u32 };' newline ...
  '@group(0) @binding(0) var<storage, read> x : array<f32>;' newline ...
  '@group(0) @binding(1) var<storage, read_write> y : array<f32>;' newline ...
  '@group(0) @binding(2) var<uniform> coefficients : Coefficients;' newline ...
  '@compute @workgroup_size(64)' newline ...
  'fn affine(@builtin(global_invocation_id) id : vec3<u32>) {' newline ...
  '  if (id.x < coefficients.count) { y[id.x] = coefficients.scale * x[id.x] + coefficients.offset; }' newline ...
  '}'];
k = parallel.gpu.WGSLKernel(src);
x = gpuArray(single(1:100));
assert_checkerror('feval(k, x, x)', 'WGSLKernel: the constant ''coefficients'' has no value: set it with setConstantMemory.');
setConstantMemory(k, 'coefficients', [typecast(single([2 0.5]), 'uint32'), uint32([100 0])]);
y = feval(k, x, zeros(1, 100, 'single', 'gpuArray'));
assert_isapprox(gather(y), single(2 * (1:100) + 0.5), 1e-6);
setConstantMemory(k, 'coefficients', [typecast(single([-1 0]), 'uint32'), uint32([50 0])]);
y = feval(k, x, zeros(1, 100, 'single', 'gpuArray'));
assert_isequal(gather(y(1:50)), single(-(1:50)));
assert_isequal(gather(y(51:100)), zeros(1, 50, 'single'));
assert_checkerror('setConstantMemory(k, ''other'', 1)', 'WGSLKernel: the kernel has no uniform binding called ''other''.');
assert_checkerror('setConstantMemory(k, ''coefficients'')', 'WGSLKernel: setConstantMemory expects name and value pairs.');
%=============================================================================
