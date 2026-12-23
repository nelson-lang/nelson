%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [A, B, C, D] = realizeFactors(z, p, k)
  % states of k * prod(s - z) / prod(s - p), as a series of sections of order one or two
  sections = arrangeSections(z, p);
  count = numel(sections);
  A = [];
  B = zeros(0, 1);
  C = zeros(1, 0);
  D = 1;
  for i = 1:count
    [a, b, c, d] = realizeSection(sections{i}{1}, sections{i}{2});
    % the new section feeds the previous ones
    A = [A, B * c; zeros(size(a, 1), size(A, 2)), a];
    C = [C, D * c];
    B = [B * d; b];
    D = D * d;
  end
  D = D * k;
  gain = 1;
  if any(C ~= 0)
    gain = pow2(round(log2(abs(k) * norm(C, 1) / norm(B, 1)) / 2));
  end
  B = B * gain;
  C = C * (k / gain);
end
%=============================================================================
function [a, b, c, d] = realizeSection(z, p)
  d = double(numel(z) == numel(p));
  if isscalar(p)
    a = p;
    c = 1;
    if d == 1
      c = p - z;
    end
    b = sqrt(abs(c));
    if b == 0
      b = 1;
    end
    c = c / b;
    return
  end
  numerator = [zeros(1, 2 - numel(z)), real(poly(reshape(z, 1, [])))];
  rest = numerator - d * real(poly(reshape(p, 1, [])));
  if isreal(p)
    a = [p(1), 1; 0, p(2)];
    coupling = 1;
    shift = p(1);
  else
    w = abs(imag(p(1)));
    a = [real(p(1)), w; -w, real(p(1))];
    coupling = w;
    shift = real(p(1));
  end
  % rest = c(2) * (s - shift) + c(1) * coupling
  c = [(rest(3) + shift * rest(2)) / coupling, rest(2)];
  scale = sqrt(norm(c));
  if scale == 0
    scale = 1;
  end
  b = [0; scale];
  c = c / scale;
end
%=============================================================================
function sections = arrangeSections(z, p)
  [zeroPairs, z] = conjugatePairs(z);
  [polePairs, p] = conjugatePairs(p);
  % two real poles form a section when there are too many pairs of zeros
  blocks = {};
  for k = 1:numel(polePairs)
    blocks{end + 1} = {[], polePairs{k}};
  end
  missing = max(numel(zeroPairs) - numel(polePairs), 0);
  for k = 1:missing
    blocks{end + 1} = {[], p(1:2)};
    p(1:2) = [];
  end
  for k = 1:numel(p)
    blocks{end + 1} = {[], p(k)};
  end
  sizes = cellfun(@(block) min(abs(block{2})), blocks);
  [~, order] = sort(sizes);
  sections = blocks(order);
  capacity = cellfun(@(block) numel(block{2}), sections);
  for k = 1:numel(zeroPairs)
    target = find(capacity == 2, 1);
    sections{target}{1} = zeroPairs{k};
    capacity(target) = 0;
  end
  % one zero for each section, and the others for the last sections of order two
  free = find(capacity > 0);
  received = zeros(1, numel(sections));
  used = min(numel(free), numel(z));
  received(free(1:used)) = 1;
  extra = numel(z) - used;
  for target = fliplr(find(capacity == 2))
    if extra > 0
      received(target) = 2;
      extra = extra - 1;
    end
  end
  first = 1;
  for k = find(received)
    sections{k}{1} = z(first:first + received(k) - 1);
    first = first + received(k);
  end
end
%=============================================================================
function [pairs, others] = conjugatePairs(roots)
  % pairs of conjugate roots, and the other roots, sorted by magnitude
  [~, order] = sort(abs(roots));
  roots = reshape(roots(order), [], 1);
  pairs = {};
  others = zeros(0, 1);
  tol = 1e-10 * max([1; abs(roots)]);
  while ~isempty(roots)
    root = roots(1);
    roots(1) = [];
    if abs(imag(root)) <= tol
      others(end + 1, 1) = real(root);
      continue
    end
    partner = find(abs(roots - conj(root)) <= tol, 1);
    if isempty(partner)
      others(end + 1, 1) = root;
    else
      pairs{end + 1} = [root; conj(root)];
      roots(partner) = [];
    end
  end
end
%=============================================================================
