%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% arrayfun with a function of the path: statements, if / while / for, several outputs, rand.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
folder = tempname();
mkdir(folder);
addpath(folder);
cleanupFolder = onCleanup(@() cleanupTemporary(folder));
%=============================================================================
write_function(folder, 'gpuaf_mandel', {
  'function count = gpuaf_mandel(x, y)'
  '  zr = 0; zi = 0; count = 0;'
  '  for k = 1:40'
  '    t = zr * zr - zi * zi + x;'
  '    zi = 2 * zr * zi + y;'
  '    zr = t;'
  '    if zr * zr + zi * zi > 4'
  '      break;'
  '    end'
  '    count = count + 1;'
  '  end'
  'end'});
write_function(folder, 'gpuaf_branches', {
  'function [s, p, big] = gpuaf_branches(a, b)'
  '  s = 0; p = 1;'
  '  if a > b'
  '    s = a - b;'
  '  elseif a == b'
  '    s = a - b + 100;'
  '  else'
  '    s = b - a;'
  '  end'
  '  n = 0;'
  '  while n < 5'
  '    n = n + 1;'
  '    if mod(n, 2) == 0'
  '      continue;'
  '    end'
  '    p = p * (n + a);'
  '  end'
  '  big = s > 3;'
  '  if b < 0'
  '    return;'
  '  end'
  '  s = s + 0.5;'
  'end'});
write_function(folder, 'gpuaf_constants', {
  'function y = gpuaf_constants(x)'
  '  y = sin(pi * x) + eps + (x > Inf) + isnan(NaN);'
  'end'});
write_function(folder, 'gpuaf_random', {
  'function [u, n] = gpuaf_random(x)'
  '  u = rand + 0 * x;'
  '  n = randn + 0 * x;'
  'end'});
write_function(folder, 'gpuaf_loopsum', {
  'function s = gpuaf_loopsum(a, step)'
  '  s = 0;'
  '  for k = a:step:10'
  '    s = s + k;'
  '  end'
  '  for k = 5:-1:1'
  '    s = s + 0.5 * k;'
  '  end'
  'end'});
%=============================================================================
% mandelbrot: the loop runs on the device and gives the host result
[xs, ys] = meshgrid(linspace(-2, 0.7, 40), linspace(-1.2, 1.2, 30));
c = arrayfun(@gpuaf_mandel, gpuArray(single(xs)), gpuArray(single(ys)));
assert_istrue(isgpuarray(c));
assert_isequal(size(c), size(xs));
expected = arrayfun(@gpuaf_mandel, single(xs), single(ys));
assert_isequal(gather(c), single(expected));
% the name as text, host operands, a scalar operand that is repeated
c2 = arrayfun('gpuaf_mandel', gpuArray(single(xs)), gpuArray(single(ys)));
assert_isequal(gather(c2), gather(c));
c3 = arrayfun(@gpuaf_mandel, gpuArray(single(xs)), 0.2);
assert_isequal(gather(c3), single(arrayfun(@gpuaf_mandel, single(xs), 0.2 * ones(size(xs), 'single'))));
%=============================================================================
% if / elseif / else, while, continue, return, several outputs, a logical output
a = gpuArray(single([5 2 7 3 3 -1]));
b = gpuArray(single([2 6 7 3 -4 -2]));
[s, p, big] = arrayfun(@gpuaf_branches, a, b);
assert_istrue(isgpuarray(s) && isgpuarray(p) && isgpuarray(big));
assert_isequal(classUnderlying(big), 'logical');
[es, ep, eb] = arrayfun(@gpuaf_branches, gather(a), gather(b));
assert_isequal(gather(s), single(es));
assert_isequal(gather(p), single(ep));
assert_isequal(gather(big), logical(eb));
% fewer outputs than the function declares
s1 = arrayfun(@gpuaf_branches, a, b);
assert_isequal(gather(s1), single(es));
[s2, p2] = arrayfun(@gpuaf_branches, a, b);
assert_isequal(gather(p2), single(ep));
% constants of the language
y = arrayfun(@gpuaf_constants, gpuArray(single([0 0.5 1])));
assert_isapprox(gather(y), single(arrayfun(@gpuaf_constants, single([0 0.5 1]))), 1e-6);
% ranges with a step
r = arrayfun(@gpuaf_loopsum, gpuArray(single([1 2 3 4])), gpuArray(single([1 2 3 2])));
assert_isequal(gather(r), single(arrayfun(@gpuaf_loopsum, single([1 2 3 4]), single([1 2 3 2]))));
%=============================================================================
% rand and randn: independent streams per element, reproducible with the device seed
gpurng(9);
[u, n] = arrayfun(@gpuaf_random, gpuArray(zeros(2000, 1, 'single')));
hu = gather(u);
hn = gather(n);
assert_istrue(all(hu >= 0 & hu < 1));
assert_istrue(abs(mean(hu) - 0.5) < 0.05);
assert_istrue(abs(mean(hn)) < 0.1);
assert_istrue(abs(std(hn) - 1) < 0.1);
assert_istrue(numel(unique(hu)) > 1900);
gpurng(9);
u2 = arrayfun(@gpuaf_random, gpuArray(zeros(2000, 1, 'single')));
assert_isequal(gather(u2), hu);
%=============================================================================
% constructs the kernel cannot run are errors that name them
write_function(folder, 'gpuaf_indexed', {
  'function y = gpuaf_indexed(x)'
  '  v = 0;'
  '  v(1) = x;'
  '  y = x;'
  'end'});
write_function(folder, 'gpuaf_literal', {
  'function y = gpuaf_literal(x)'
  '  v = [1 2 3];'
  '  y = x;'
  'end'});
write_function(folder, 'gpuaf_switch', {
  'function y = gpuaf_switch(x)'
  '  switch x'
  '    case 1'
  '      y = 1;'
  '    otherwise'
  '      y = 2;'
  '  end'
  'end'});
write_function(folder, 'gpuaf_calls', {
  'function y = gpuaf_calls(x)'
  '  y = gpuaf_unknown_function(x);'
  'end'});
write_function(folder, 'gpuaf_unassigned', {
  'function y = gpuaf_unassigned(x)'
  '  z = x;'
  'end'});
assert_checkerror('arrayfun(@gpuaf_indexed, gpuArray(single([1 2])))', 'arrayfun: this function cannot run on the GPU because of an indexed assignment (''v(...) = ...'').');
assert_checkerror('arrayfun(@gpuaf_literal, gpuArray(single([1 2])))', 'arrayfun: this function cannot run on the GPU because of a matrix or vector literal (''[...]'').');
assert_checkerror('arrayfun(@gpuaf_switch, gpuArray(single([1 2])))', 'arrayfun: this function cannot run on the GPU because of ''switch''.');
assert_checkerror('arrayfun(@gpuaf_calls, gpuArray(single([1 2])))', 'arrayfun: this function cannot run on the GPU because of unsupported function ''gpuaf_unknown_function''.');
assert_checkerror('arrayfun(@gpuaf_unassigned, gpuArray(single([1 2])))', 'arrayfun: this function cannot run on the GPU because of the output ''y'' is never assigned.');
% an anonymous function keeps its host fallback
f = arrayfun(@(x) numel(num2str(x)), gpuArray(single([1 22 333])));
assert_isequal(gather(f), single([1 2 3]));
%=============================================================================
function write_function(folder, name, lines)
  fid = fopen([folder filesep name '.m'], 'wt');
  for k = 1:numel(lines)
    fprintf(fid, '%s\n', lines{k});
  end
  fclose(fid);
  rehash();
end
%=============================================================================
function cleanupTemporary(folder)
  rmpath(folder);
  rmdir(folder, 's');
end
%=============================================================================
