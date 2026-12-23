%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = removeIsolatedStates(sys)
  % drops the states and internal delays not driven by an input, or not seen by an output
  [A, B, C, D, E, delays] = fullMatrices(sys);
  n = size(A, 1);
  count = numel(delays);
  if n + count == 0
    return
  end
  [ny, nu] = size(sys);
  links = [A ~= 0, B(:, nu + 1:end) ~= 0; C(ny + 1:end, :) ~= 0, D(ny + 1:end, nu + 1:end) ~= 0];
  if ~isempty(E)
    links(1:n, 1:n) = links(1:n, 1:n) | E ~= 0;
  end
  driven = any([B(:, 1:nu); D(ny + 1:end, 1:nu)] ~= 0, 2);
  seen = any([C(1:ny, :), D(1:ny, nu + 1:end)] ~= 0, 1).';
  driven = spread(links, driven);
  seen = spread(links.', seen);
  kept = driven & seen;
  if all(kept)
    return
  end
  states = find(kept(1:n));
  channels = find(kept(n + 1:end));
  rows = [1:ny, ny + channels(:).'];
  columns = [1:nu, nu + channels(:).'];
  if isempty(states)
    A = [];
    E = [];
  else
    A = A(states, states);
    if ~isempty(E)
      E = E(states, states);
    end
  end
  for name = {'StateNameValue', 'StatePathValue', 'StateUnitValue'}
    values = sys.(name{1});
    if ~isempty(values)
      sys.(name{1}) = reshape(values(states), [], 1);
    end
  end
  sys = withMatrices(sys, A, B(states, columns), C(rows, states), D(rows, columns), E, delays(channels));
end
%=============================================================================
function reached = spread(links, reached)
  changed = true;
  while changed
    next = reached | any(links(:, reached), 2);
    changed = ~isequal(next, reached);
    reached = next;
  end
end
%=============================================================================
