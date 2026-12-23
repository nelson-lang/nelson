%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [num, den, rest] = fractionalDelay(samples, order)
  % all-pass filter for the fractional part of a delay (Thiran), and the whole samples left
  num = 1;
  den = 1;
  rest = round(samples);
  if order == 0 || abs(samples - rest) <= 1e-10 * max(samples, 1)
    return
  end
  order = min(order, floor(samples) + 1);
  part = samples - floor(samples) + order - 1;
  den = ones(1, order + 1);
  for k = 1:order
    terms = part - order + (0:order);
    den(k + 1) = (-1) ^ k * nchoosek(order, k) * prod(terms ./ (terms + k));
  end
  num = fliplr(den);
  rest = floor(samples) + 1 - order;
end
%=============================================================================
