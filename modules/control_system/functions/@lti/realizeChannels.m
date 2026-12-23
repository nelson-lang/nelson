%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [A, B, C, D, E] = realizeChannels(sys)
  % states of a tf or zpk model, shared by the channels with the same denominator
  [ny, nu] = size(sys);
  if isempty(sys)
    A = [];
    B = zeros(0, nu);
    C = zeros(ny, 0);
    D = zeros(ny, nu);
    E = [];
    return
  end
  terms = channelTerms(sys);
  isFactored = isa(sys, 'zpk');
  byInput = groupChannels(terms, isFactored);
  byOutput = groupChannels(terms.', isFactored);
  if sum([byOutput.order]) < sum([byInput.order])
    [A, C, B, D, E] = realizeGroups(byOutput, nu, ny, true);
    A = A.';
    B = B.';
    C = C.';
    D = D.';
    E = E.';
  else
    [A, B, C, D, E] = realizeGroups(byInput, ny, nu, false);
  end
end
%=============================================================================
function groups = groupChannels(terms, isFactored)
  % channels of a same column, together when all of them have the same denominator
  groups = struct('column', {}, 'rows', {}, 'terms', {}, 'order', {}, 'isFactored', {});
  for j = 1:size(terms, 2)
    column = struct('column', {}, 'rows', {}, 'terms', {}, 'order', {}, 'isFactored', {});
    denominators = {};
    for i = 1:size(terms, 1)
      [term, denominator, order] = describeTerm(terms{i, j}, isFactored);
      if isempty(term)
        continue
      end
      column(end + 1) = struct('column', j, 'rows', i, 'terms', {{term}}, 'order', order, 'isFactored', isFactored);
      if order > 0
        denominators{end + 1} = denominator;
      end
    end
    if numel(denominators) > 1 && all(cellfun(@(x) isequal(x, denominators{1}), denominators))
      isDynamic = [column.order] > 0;
      shared = column(isDynamic);
      shared(1).rows = [shared.rows];
      shared(1).terms = [shared.terms];
      shared(1).order = max([shared.order]);
      column = [column(~isDynamic), shared(1)];
    end
    groups = [groups, column];
  end
end
%=============================================================================
function [term, denominator, order] = describeTerm(term, isFactored)
  % term is empty for a channel equal to zero
  if isFactored
    denominator = term{2};
    order = max(numel(term{1}), numel(term{2}));
    isZero = term{3} == 0;
  else
    [numerator, denominator] = normalizedTerm(term);
    term = {numerator, denominator};
    order = max(numel(numerator), numel(denominator)) - 1;
    isZero = all(numerator == 0);
  end
  if isZero
    term = {};
  end
end
%=============================================================================
function [numerator, denominator] = normalizedTerm(term)
  numerator = withoutLeadingZeros(term{1});
  denominator = withoutLeadingZeros(term{2});
  numerator = numerator / denominator(1);
  denominator = denominator / denominator(1);
end
%=============================================================================
function p = withoutLeadingZeros(p)
  first = find(p ~= 0, 1);
  if isempty(first)
    p = 0;
  else
    p = p(first:end);
  end
end
%=============================================================================
function [A, B, C, D, E] = realizeGroups(groups, ny, nu, isReversed)
  A = [];
  B = zeros(0, nu);
  C = zeros(ny, 0);
  D = zeros(ny, nu);
  E = [];
  isDescriptor = false;
  for k = 1:numel(groups)
    group = groups(k);
    if group.isFactored && isscalar(group.rows) && numel(group.terms{1}{1}) <= numel(group.terms{1}{2})
      term = group.terms{1};
      [a, b, c, d] = lti.realizeFactors(term{1}, term{2}, term{3});
      e = [];
    else
      [a, b, c, d, e] = realizePolynomials(group);
    end
    n = size(a, 1);
    D(group.rows, group.column) = d;
    if n == 0
      continue
    end
    isDescriptor = isDescriptor || ~isempty(e);
    if isempty(e)
      e = eye(n);
    end
    if isReversed
      a = a(n:-1:1, n:-1:1);
      e = e(n:-1:1, n:-1:1);
      b = b(n:-1:1, :);
      c = c(:, n:-1:1);
    end
    first = size(A, 1);
    A = blkdiag(A, a);
    E = blkdiag(E, e);
    B(first + (1:n), group.column) = b;
    C(group.rows, first + (1:n)) = c;
  end
  if ~isDescriptor
    E = [];
  end
end
%=============================================================================
function [a, b, c, d, e] = realizePolynomials(group)
  count = numel(group.terms);
  numerators = cell(count, 1);
  len = 0;
  for k = 1:count
    term = group.terms{k};
    if group.isFactored
      numerators{k} = term{3} * poly(reshape(term{1}, 1, []));
      denominator = poly(reshape(term{2}, 1, []));
    else
      numerators{k} = term{1};
      denominator = term{2};
    end
    len = max([len, numel(numerators{k}), numel(denominator)]);
  end
  numerator = zeros(count, len);
  for k = 1:count
    numerator(k, :) = [zeros(1, len - numel(numerators{k})), numerators{k}];
  end
  [a, b, c, d, e] = compreal(numerator, [zeros(1, len - numel(denominator)), denominator]);
end
%=============================================================================
