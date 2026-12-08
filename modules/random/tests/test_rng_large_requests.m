%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A large request is filled in parallel ('philox', 'threefry') or from states
% jumped ahead ('combRecursive'): it gives the values and the final state of
% a sequence of small requests.
n = 70001;
generators = {'philox', 'threefry', 'combRecursive'};
draws = {@(m) rand(1, m), @(m) randn(1, m), @(m) randi(50, 1, m), @(m) rand(1, m, 'single')};
for g = 1:numel(generators)
  for d = 1:numel(draws)
    for offset = 0:3
      rng(3, generators{g});
      rand(1, offset);
      A = draws{d}(n);
      stateA = rng();
      nextA = rand(1, 3);
      rng(3, generators{g});
      rand(1, offset);
      B = zeros(1, n, class(A));
      k = 1;
      while k <= n
        m = min(4099, n - k + 1);
        B(k:k + m - 1) = draws{d}(m);
        k = k + m;
      end
      stateB = rng();
      nextB = rand(1, 3);
      asserts.isequal(A, B);
      asserts.isequal(stateA.State, stateB.State);
      asserts.isequal(nextA, nextB);
    end
  end
end
%=============================================================================
% A complex normal value: each part is a real normal value divided by sqrt(2).
for g = {'twister', 'philox', 'threefry', 'combRecursive'}
  rng(5, g{1});
  N = randn(1, 400);
  rng(5, g{1});
  C = randn(1, 200, 'like', 1i);
  asserts.isequal(real(C), N(1:2:end) / sqrt(2));
  asserts.isequal(imag(C), N(2:2:end) / sqrt(2));
  rng(5, g{1});
  C = randn(1, 200, 'like', single(1i));
  asserts.isequal(real(C), single(N(1:2:end) / sqrt(2)));
  asserts.isequal(imag(C), single(N(2:2:end) / sqrt(2)));
end
%=============================================================================
