%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Normalization 'percentage': the probability times 100.
%=============================================================================
f = figure('Visible', 'off');
h = histogram([1 2 2 3 3 3], 'Normalization', 'percentage');
assert_isequal(h.Normalization, 'percentage');
assert_isapprox(h.Values, [100 / 6, 100 / 3, 50], 1e-12);
h.Normalization = 'count';
assert_isequal(h.Values, [1 2 3]);
h.Normalization = 'percentage';
assert_isapprox(h.Values, [100 / 6, 100 / 3, 50], 1e-12);
delete(f);
%=============================================================================
f = figure('Visible', 'off');
h2 = histogram2([1 1 2 3], [1 2 2 3], [0 2 4], [0 2 4], 'Normalization', 'percentage');
assert_isequal(h2.Normalization, 'percentage');
assert_isapprox(h2.Values, [25 25; 0 50], 1e-12);
delete(f);
%=============================================================================
% polarhistogram takes every normalization of histogram
f = figure('Visible', 'off');
counts = [];
for n = {'count', 'probability', 'percentage', 'countdensity', 'pdf', 'cumcount', 'cdf'}
  h = polarhistogram([0.1 0.2 1 2 2 3], 'Normalization', n{1});
  assert_isequal(h.Normalization, n{1});
  if strcmp(n{1}, 'count')
    counts = h.Values;
  elseif strcmp(n{1}, 'percentage')
    assert_isapprox(h.Values, 100 * counts / sum(counts), 1e-12);
  end
end
delete(f);
%=============================================================================
