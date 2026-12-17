%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ADV-CLI MODE-->
%=============================================================================
f = figure();
f.DrawLater = 'on';
colormaps = {'autumn'; 'bone'; 'colorcube'; 'cool'; 'copper'; 'gray'};

for k = 1:numel(colormaps)
  mapName = colormaps{k};
  subplot(2, 3, k);
  surf(peaks);
  ax = gca();
  colormap(ax, mapName);
  title(mapName);
  grid off
  view(-30, 10)
end
f.DrawLater = 'off';
%=============================================================================
