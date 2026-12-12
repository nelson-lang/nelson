%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Every result must equal the host result when the buffers reused for the results
% start full of NaN (so a kernel that leaves an output element unwritten is seen),
% and when buffers are not reused at all.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
rng(42);
A = single(rand(12, 9)) - 0.5;
B = single(rand(12, 9)) + 0.5;
S = single(rand(9, 9)) + 4 * eye(9, 'single');
V = single(rand(1, 108));
C = complex(single(rand(12, 9)), single(rand(12, 9)));
T = single(rand(4, 5, 6));
I = int32(reshape(1:108, 12, 9));
U = uint8(reshape(mod(0:107, 250), 12, 9));
L = A > 0;
cases = {
  @(a, b) a + b, {A, B};
  @(a, b) a - b, {A, B};
  @(a, b) a .* b, {A, B};
  @(a, b) a ./ b, {A, B};
  @(a, b) a .^ 2, {A, B};
  @(a, b) b .^ a, {A, B};
  @(a, b) a + 3, {A, B};
  @(a, b) a + b(:, 1), {A, B};
  @(a, b) a(1, :) + b(:, 1), {A, B};
  @(a, b) a * b', {A, B};
  @(a, b) a' * b, {A, B};
  @(a, b) a * b(1:9, 1), {A, B};
  @(a, b) a(:, 1)' * b(:, 1), {A, B};
  @(a, b) a(:, 1) * b(:, 1)', {A, B};
  @(a, b) a.', {A, B};
  @(a, b) a', {C, B};
  @(a, b) a * b', {C, C};
  @(a, b) a .* b, {C, B};
  @(a, b) reshape(a, 9, 12), {A, B};
  @(a, b) a(:), {A, B};
  @(a, b) a(5), {A, B};
  @(a, b) a([3 1 108 7 7]), {A, B};
  @(a, b) a(2:5, :), {A, B};
  @(a, b) a(:, [9 1 1]), {A, B};
  @(a, b) a([12 1], [2 2 5]), {A, B};
  @(a, b) a(end:-1:1, end:-1:1), {A, B};
  @(a, b) a(2:3, :, [1 6]), {T, B};
  @(a, b) a(:, :, 3), {T, B};
  @(a, b) a(4, 5, 6), {T, B};
  @(a, b) a(:, 7), {T, B};
  @(a, b) a(2, :), {T, B};
  @(a, b) a([1 4], [5 1], [6 6 2]), {T, B};
  @(a, b) a(3, 2:8), {C, B};
  @(a, b) a(b > 1), {A, B};
  @(a, b) [a, b], {A, B};
  @(a, b) [a; b], {A, B};
  @(a, b) [a, b; b, a], {A, B};
  @(a, b) cat(3, a, b, a), {A, B};
  @(a, b) repmat(a, 2, 3), {A, B};
  @(a, b) circshift(a, [2 -1]), {A, B};
  @(a, b) flip(a, 2), {A, B};
  @(a, b) fliplr(a), {A, B};
  @(a, b) flipud(a), {A, B};
  @(a, b) permute(a, [3 1 2]), {T, B};
  @(a, b) rot90(a), {A, B};
  @(a, b) kron(a(1:3, 1:2), b(1:2, 1:3)), {A, B};
  @(a, b) tril(a), {A, B};
  @(a, b) triu(a, 1), {A, B};
  @(a, b) diag(a), {S, B};
  @(a, b) diag(a(:, 1)), {S, B};
  @(a, b) diff(a), {A, B};
  @(a, b) diff(a, 1, 2), {A, B};
  @(a, b) cumsum(a), {A, B};
  @(a, b) cumsum(a, 2), {A, B};
  @(a, b) cumprod(b), {A, B};
  @(a, b) cummax(a), {A, B};
  @(a, b) sum(a), {A, B};
  @(a, b) sum(a, 2), {A, B};
  @(a, b) sum(a(:)), {A, B};
  @(a, b) sum(a, 3), {T, B};
  @(a, b) prod(b), {A, B};
  @(a, b) max(a), {A, B};
  @(a, b) min(a, [], 2), {A, B};
  @(a, b) max(a, b), {A, B};
  @(a, b) mean(a), {A, B};
  @(a, b) var(a), {A, B};
  @(a, b) std(a, 0, 2), {A, B};
  @(a, b) median(a), {A, B};
  @(a, b) any(a > 0.4), {A, B};
  @(a, b) all(b > 0.6, 2), {A, B};
  @(a, b) sort(a), {A, B};
  @(a, b) sort(a, 2, 'descend'), {A, B};
  @(a, b) abs(a), {A, B};
  @(a, b) abs(a), {C, B};
  @(a, b) sqrt(b), {A, B};
  @(a, b) sqrt(complex(a)), {A, B};
  @(a, b) log(b), {A, B};
  @(a, b) log(complex(a)), {A, B};
  @(a, b) exp(a), {A, B};
  @(a, b) sin(a) + cos(b), {A, B};
  @(a, b) atan2(a, b), {A, B};
  @(a, b) hypot(a, b), {A, B};
  @(a, b) mod(a, 0.3), {A, B};
  @(a, b) rem(a, b), {A, B};
  @(a, b) round(a * 10), {A, B};
  @(a, b) floor(a * 10) + ceil(b), {A, B};
  @(a, b) sign(a), {A, B};
  @(a, b) real(a), {C, B};
  @(a, b) imag(a), {C, B};
  @(a, b) conj(a), {C, B};
  @(a, b) angle(a), {C, B};
  @(a, b) complex(a, b), {A, B};
  @(a, b) exp(a), {C, B};
  @(a, b) a == b, {A, A};
  @(a, b) a < b, {A, B};
  @(a, b) a & ~b, {L, A > 0.2};
  @(a, b) xor(a, b), {L, A > 0.2};
  @(a, b) isnan(a ./ (a > 0)), {A, B};
  @(a, b) a + b, {I, I};
  @(a, b) a .* b, {I, int32(3)};
  @(a, b) a - b, {U, uint8(100)};
  @(a, b) a + b, {U, U};
  @(a, b) int32(a * 100), {A, B};
  @(a, b) uint8(b * 100), {A, B};
  @(a, b) single(a), {I, B};
  @(a, b) logical(a > 0), {A, B};
  @(a, b) bitand(a, b), {I, int32(7)};
  @(a, b) conv2(a, b(1:3, 1:3)), {A, B};
  @(a, b) conv2(a, b(1:3, 1:3), 'same'), {A, B};
  @(a, b) conv2(a, b(1:3, 1:3), 'valid'), {A, B};
  @(a, b) conv(a, b(1:5)), {V, V};
  @(a, b) filter([1 2 1] / 4, 1, a), {V, V};
  @(a, b) fft(a), {A, B};
  @(a, b) fft(a, [], 2), {A, B};
  @(a, b) abs(ifft(fft(a))), {A, B};
  @(a, b) abs(fft2(a)), {A, B};
  @(a, b) fft(a), {V, V};
  @(a, b) trapz(a), {A, B};
  @(a, b) a \ b, {S, S(:, 1:3)};
  @(a, b) inv(a), {S, B};
  @(a, b) det(a), {S, B};
  @(a, b) norm(a), {S, B};
  @(a, b) dot(a, b), {A, B};
  @(a, b) pagemtimes(a, permute(a, [2 1 3])), {T, B};
  @(a, b) pagemtimes(a, b(1:5, 1:2)), {T, B};
  @(a, b) pagemtimes(b(1:3, 1:4), a), {T, B};
  @(a, b) arrayfun(@(x, y) x * y + sin(x) - 2, a, b), {A, B};
  @(a, b) zeros(size(a), 'like', a), {A, B};
  @(a, b) ones(size(a), 'like', a) + 0 * b, {A, B};
  @(a, b) eye(size(a), 'like', a), {A, B};
  @(a, b) eye(size(a), 'like', a), {S, B};
  @(a, b) cast(a, 'like', b), {I, A};
  @(a, b) nnz(a > 0), {A, B};
  @(a, b) find(a > 0.3), {A, B};
  @(a, b) cumsum(a(:, 1:2), 2) + mean(b, 2), {A, B};
  @(a, b) squeeze(sum(a, 2)), {T, B};
  @(a, b) max(a, [], 3), {T, B};
  @(a, b) numel(a) + sum(b(:)) * 0, {A, B};
  };
%=============================================================================
for mode = {'poison', 'no pool'}
  if strcmp(mode{1}, 'poison')
    previousPoison = nelson.gpu.internal.debug('poison', true);
    previousPool = nelson.gpu.internal.debug('pool', true);
  else
    previousPoison = nelson.gpu.internal.debug('poison', false);
    previousPool = nelson.gpu.internal.debug('pool', false);
  end
  failures = {};
  try
    for k = 1:size(cases, 1)
      f = cases{k, 1};
      args = cases{k, 2};
      expected = f(args{1}, args{2});
      ga = gpuArray(args{1});
      gb = gpuArray(args{2});
      for repeat = 1:2
        r = f(ga, gb);
      end
      if isgpuarray(r)
        r = gather(r);
      end
      e = double(expected(:));
      g = double(r(:));
      same = isequal(size(r), size(expected)) && isequal(isnan(e), isnan(g)) && isequal(isinf(e), isinf(g));
      if same
        m = isfinite(e);
        same = isempty(e(m)) || (max(abs(e(m) - g(m))) <= 2e-3 * (1 + max(abs(e(m)))));
      end
      if ~same
        failures{end + 1} = func2str(f);
      end
    end
  catch ex
    nelson.gpu.internal.debug('poison', previousPoison);
    nelson.gpu.internal.debug('pool', previousPool);
    rethrow(ex);
  end
  nelson.gpu.internal.debug('poison', previousPoison);
  nelson.gpu.internal.debug('pool', previousPool);
  assert_isequal(failures, {});
end
%=============================================================================
