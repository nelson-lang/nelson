%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function objects = fontObjects(targets, property)
  % objects under the targets that have the property, the title and labels of axes included
  found = arrayfun(@(t) reshape(findall(t, '-property', property), [], 1), targets(:), ...
    'UniformOutput', false);
  objects = vertcat(gobjects(0, 1), found{:});
  decorations = arrayfun(@axesDecorations, objects, 'UniformOutput', false);
  decorations = vertcat(gobjects(0, 1), decorations{:});
  if ~isempty(decorations)
    isNew = arrayfun(@(h) ~any(objects == h), decorations);
    objects = [objects; decorations(isNew)];
  end
end
%=============================================================================
function decorations = axesDecorations(ax)
  decorations = gobjects(0, 1);
  if ~isprop(ax, 'TitleFontSizeMultiplier')
    return
  end
  names = {'Title', 'Subtitle', 'XLabel', 'YLabel', 'ZLabel'};
  names = names(cellfun(@(name) isprop(ax, name), names));
  found = cellfun(@(name) get(ax, name), names, 'UniformOutput', false);
  keep = cellfun(@(h) isscalar(h) && isgraphics(h), found);
  if any(keep)
    decorations = vertcat(found{keep});
  end
end
%=============================================================================
