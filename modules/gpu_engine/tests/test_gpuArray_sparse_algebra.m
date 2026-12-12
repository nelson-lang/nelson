%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
previous = nelson.gpu.internal.doublePolicy('silent');
rng(7);
A = sprand(50, 40, 0.1);
B = sprand(50, 40, 0.1);
C = sprand(40, 30, 0.1);
GA = gpuArray(A);
GB = gpuArray(B);
GC = gpuArray(C);
%=============================================================================
% operations between two sparse matrices stay sparse on the device
R = GA + GB;
assert_istrue(issparse(R));
assert_istrue(isgpuarray(R));
assert_isapprox(full(gather(R)), full(A + B), 1e-6);
assert_isapprox(full(gather(GA - GB)), full(A - B), 1e-6);
assert_isequal(nnz(GA - GA), 0);
assert_isapprox(full(gather(GA .* GB)), full(A .* B), 1e-6);
assert_isapprox(full(gather(max(GA, GB))), full(max(A, B)), 1e-6);
assert_isapprox(full(gather(min(GA, -GB))), full(min(A, -B)), 1e-6);
P = GA * GC;
assert_istrue(issparse(P));
assert_isapprox(full(gather(P)), full(A * C), 1e-5);
assert_isapprox(full(gather(GA' * GA)), full(A' * A), 1e-5);
assert_isapprox(full(gather(gpuArray(C(1:30, :))^3)), full(C(1:30, :)^3), 1e-5);
assert_isapprox(full(gather(kron(GC(1:5, 1:4), GA(1:6, 1:3)))), full(kron(C(1:5, 1:4), A(1:6, 1:3))), 1e-6);
%=============================================================================
% concatenation, blocks, triangles, reshape
assert_isapprox(full(gather([GA; GB])), full([A; B]), 1e-6);
assert_isapprox(full(gather([GA, GB])), full([A, B]), 1e-6);
assert_isapprox(full(gather([GA, gpuArray(full(B))])), full([A, B]), 1e-6);
assert_isapprox(full(gather(cat(1, GA, GB, GA))), full(cat(1, A, B, A)), 1e-6);
X = GA(3:20, 5:30);
assert_istrue(issparse(X));
assert_isapprox(full(gather(X)), full(A(3:20, 5:30)), 1e-6);
assert_isapprox(full(gather(GA(7, :))), full(A(7, :)), 1e-6);
assert_isapprox(full(gather(GA(:, 9))), full(A(:, 9)), 1e-6);
assert_isapprox(full(gather(GA([2 9 4], 1:3))), full(A([2 9 4], 1:3)), 1e-6);
assert_isapprox(full(gather(tril(GA))), full(tril(A)), 1e-6);
assert_isapprox(full(gather(triu(GA, 2))), full(triu(A, 2)), 1e-6);
assert_isapprox(full(gather(tril(GA, -3))), full(tril(A, -3)), 1e-6);
assert_isapprox(full(gather(reshape(GA, 100, 20))), full(reshape(A, 100, 20)), 1e-6);
assert_isapprox(full(gather(reshape(GA, [], 25))), full(reshape(A, [], 25)), 1e-6);
assert_isequal(full(gather(spones(GA))), full(spones(A)));
%=============================================================================
% reductions and structure
assert_isapprox(full(gather(max(GA))), full(max(A)), 1e-6);
assert_isapprox(full(gather(min(GA, [], 2))), full(min(A, [], 2)), 1e-6);
assert_isapprox(full(gather(max(GA, [], 'all'))), full(max(A, [], 'all')), 1e-6);
[lo, hi] = bounds(GA);
[lo2, hi2] = bounds(full(A));
assert_isapprox(full(gather(lo)), lo2, 1e-6);
assert_isapprox(full(gather(hi)), hi2, 1e-6);
S = A(1:40, :) + A(1:40, :)';
GS = gpuArray(S);
assert_istrue(issymmetric(GS));
assert_istrue(ishermitian(GS));
assert_isfalse(issymmetric(GA(1:40, :)));
assert_isapprox(double(gather(trace(GS))), trace(full(S)), 1e-5);
assert_istrue(istril(tril(GA)));
assert_istrue(istriu(triu(GA)));
assert_istrue(isdiag(gpuArray(speye(5))));
assert_isfalse(isdiag(GA));
assert_isequal(isbanded(GA, 10, 10), isbanded(full(A), 10, 10));
assert_istrue(isequal(GA, GA));
assert_isfalse(isequal(GA, GB));
assert_istrue(isequal(GA, gpuArray(full(A))));
%=============================================================================
% element-wise functions: f(0) = 0 on the stored values, otherwise on the dense form
assert_istrue(issparse(cos(GA)));
assert_isapprox(full(gather(cos(GA))), full(cos(A)), 1e-6);
assert_isapprox(full(gather(exp(GA))), full(exp(A)), 1e-6);
assert_isequal(full(gather(GA > 0.5)), full(A > 0.5));
assert_isfalse(issparse(GA + 1));
assert_isapprox(gather(GA + 1), full(A + 1), 1e-6);
assert_isapprox(full(gather(GA .* gpuArray(full(B)))), full(A .* B), 1e-6);
assert_isapprox(full(gather(GA ./ 2)), full(A ./ 2), 1e-6);
assert_isapprox(full(gather(2 .^ GA)), full(2 .^ A), 1e-6);
%=============================================================================
% sparse(i, j, v) built on the device, repeated entries summed
i = gpuArray(single([1 2 2 5]));
j = gpuArray(single([1 3 3 4]));
v = gpuArray(single([1 2 3 4]));
T = sparse(i, j, v);
assert_istrue(isgpuarray(T));
assert_istrue(issparse(T));
assert_isequal(full(gather(T)), full(sparse([1 2 2 5], [1 3 3 4], [1 2 3 4])));
assert_isequal(size(sparse(i, j, v, 6, 6)), [6 6]);
assert_checkerror('sparse(gpuArray(single([0 1])), j(1:2), v(1:2))', _('Index into matrix must be positive.'));
%=============================================================================
% complex values
Z = A + 2i * B;
GZ = gpuArray(Z);
assert_isapprox(full(gather(GZ + GB)), full(Z + B), 1e-6);
assert_isapprox(full(gather(GZ * GC)), full(Z * C), 1e-5);
assert_isapprox(full(gather([GZ; GB])), full([Z; B]), 1e-6);
assert_isapprox(full(gather(GZ(2:9, 3:7))), full(Z(2:9, 3:7)), 1e-6);
assert_istrue(ishermitian(gpuArray(S + 1i * (A(1:40, :) - A(1:40, :)'))));
%=============================================================================
% rows longer than a workgroup: transpose and product sort them on the device
n = 2000;
L = sprand(n, n, 0.002) + speye(n);
L(1, :) = 1;
GL = gpuArray(L);
assert_isapprox(full(gather(GL')), full(L'), 1e-6);
assert_isapprox(full(gather(GL * GL)), full(L * L), 1e-4);
%=============================================================================
nelson.gpu.internal.doublePolicy(previous);
%=============================================================================
% sparse creators like a gpuArray
G = gpuArray(single(1));
S = speye(3, 'like', G);
assert_istrue(isgpuarray(S) && issparse(S));
assert_isequal(full(gather(S)), eye(3));
S = speye(2, 4, 'like', G);
assert_isequal(size(S), [2 4]);
S = sprand(50, 40, 0.1, 'like', G);
assert_istrue(isgpuarray(S) && issparse(S));
assert_isequal(size(S), [50 40]);
assert_istrue(all(nonzeros(gather(S)) > 0 & nonzeros(gather(S)) < 1));
S = sprandn(30, 30, 0.2, 'like', G);
assert_istrue(isgpuarray(S) && issparse(S));
S = sprandsym(30, 0.2, 'like', G);
assert_istrue(issymmetric(gather(S)));
%=============================================================================
% S(i, j) with any index vectors, on the device
rng(3);
B = sprand(60, 50, 0.1);
G = gpuArray(B);
cases = {{[3 1 7 7], ':'}, {':', [50 2 2 9]}, {[5 9 1], [4 1 3]}, {mod(1:60, 3) == 0, ':'}, {[], ':'}, {60:-1:1, 50:-1:1}};
for k = 1:numel(cases)
  c = cases{k};
  r = G(c{:});
  assert_istrue(isgpuarray(r) && issparse(r));
  assert_isequal(size(r), size(B(c{:})));
  assert_isapprox(full(gather(r)), full(B(c{:})), 1e-6);
end
assert_checkerror('G([1 61], :)', _('Index exceeds array bounds.'));
%=============================================================================
