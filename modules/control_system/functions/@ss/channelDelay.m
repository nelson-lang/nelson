%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [value, isExpressible] = channelDelay(sys)
  % internal delays seen as one delay between each input and each output
  [ny, nu] = size(sys);
  value = zeros(ny, nu);
  isExpressible = true;
  [A, B, C, D, E, delays] = fullMatrices(sys);
  count = numel(delays);
  if count == 0
    return
  end
  direct = directLinks(A, B, C, D, E);
  between = direct(ny + 1:end, nu + 1:end);
  for j = 1:nu
    % NaN marks the channels not reached from the input
    before = NaN(count, 1);
    before(direct(ny + 1:end, j)) = 0;
    for step = 1:count + 1
      previous = before;
      for k = find(~isnan(previous)).'
        next = previous(k) + delays(k);
        targets = find(between(:, k));
        isNew = isnan(before(targets));
        if any(before(targets(~isNew)) ~= next)
          isExpressible = false;
          return
        end
        before(targets(isNew)) = next;
      end
      if isequaln(previous, before)
        break
      end
    end
    after = before + delays;
    for i = 1:ny
      found = after(direct(i, nu + 1:end).' & ~isnan(after));
      if direct(i, j)
        found = [found; 0];
      end
      if ~isempty(found)
        % the delays reaching an output stay separate, even when they are equal
        if numel(found) > 1
          isExpressible = false;
          return
        end
        value(i, j) = found(1);
      end
    end
  end
end
%=============================================================================
function direct = directLinks(A, B, C, D, E)
  % inputs that act on each output without going through a delay
  direct = D ~= 0;
  if isempty(A)
    return
  end
  links = A ~= 0;
  if ~isempty(E)
    links = links | E ~= 0;
  end
  for j = 1:size(B, 2)
    driven = B(:, j) ~= 0;
    changed = any(driven);
    while changed
      next = driven | any(links(:, driven), 2);
      changed = ~isequal(next, driven);
      driven = next;
    end
    direct(:, j) = direct(:, j) | any(C(:, driven) ~= 0, 2);
  end
end
%=============================================================================
