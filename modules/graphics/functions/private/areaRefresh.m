%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws the areas of an axes again after BaseValue, XData or YData of one of
% them is dot-set. The C++ set builtin calls this with the area. The areas of
% an axes share the base value; each group of areas made by one call stacks
% its series from that base value.
function areaRefresh(h)
  if numel(h) ~= 1 || ~isgraphics(h, 'area')
    return
  end
  parent = h.Parent;
  baseValue = h.BaseValue;
  areas = findobj(parent, '-depth', 1, 'Type', 'area');
  done = false(size(areas));
  for k = 1:numel(areas)
    if areas(k).BaseValue ~= baseValue
      areas(k).BaseValue = baseValue;
    end
  end
  for k = 1:numel(areas)
    if done(k)
      continue
    end
    peers = areaPeers(areas(k));
    stackAreas(peers, baseValue);
    for p = 1:numel(peers)
      done(areas == peers(p)) = true;
    end
  end
end
%=============================================================================
function peers = areaPeers(h)
  peers = h;
  state = h.RendererState;
  if isstruct(state) && isfield(state, 'Peers')
    candidates = state.Peers;
    candidates = candidates(isgraphics(candidates, 'area'));
    if any(candidates == h)
      peers = candidates;
    end
  end
end
%=============================================================================
function stackAreas(peers, baseValue)
  % the first series spans from the base value to its data, the next ones stack on it
  lower = [];
  for k = 1:numel(peers)
    X = double(peers(k).XData(:));
    Y = double(peers(k).YData(:));
    if numel(X) ~= numel(Y)
      continue
    end
    if isempty(lower) || numel(lower) ~= numel(Y)
      lower = baseValue * ones(size(Y));
      upper = Y;
    else
      upper = lower + Y;
    end
    vertices = [X, upper, ones(size(X)); flipud(X), flipud(lower), ones(size(X))];
    set(peers(k), 'Faces', 1:size(vertices, 1), 'Vertices', vertices);
    lower = upper;
  end
end
%=============================================================================
