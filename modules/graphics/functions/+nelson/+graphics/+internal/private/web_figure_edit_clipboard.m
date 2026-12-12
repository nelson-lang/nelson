%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [record, taken] = web_figure_edit_clipboard(f, item)
  % Delete, cut, copy and paste of plot edit. The selection loses the objects inside
  % a selected object, which go with it. 'delete' and 'cut' take the selected objects
  % away as one undo step; 'copy' and 'cut' keep the records of those that can be
  % copied (not the figure, legends, colorbars, data tips and axes labels) in the
  % clipboard; 'paste' makes them again, charts and texts in the selected axes or
  % the current axes (made when there is none), axes and annotations in the figure,
  % and returns them, selected, as one undo step.
  record = [];
  taken = gobjects(0);
  selected = topSelection(f);
  switch item
    case 'delete'
      if ~isempty(selected)
        record = web_figure_objects('remove', f, selected, 'delete');
      end
    case 'copy'
      keepCopies(selected);
    case 'cut'
      copied = keepCopies(selected);
      if ~isempty(copied)
        record = web_figure_objects('remove', f, copied, 'cut');
      end
    otherwise
      [taken, added] = pasteCopies(f, selected);
      if ~isempty(added)
        record = web_figure_objects('added', f, added, 'paste');
      end
  end
end
%=============================================================================
function selected = topSelection(f)
  % the selected objects but the figure, without those inside another selected one,
  % nor the labels of the axes, which are not children
  selected = findall(f, 'Selected', 'on');
  selected = selected(arrayfun(@(o) ~isequal(o, f) && isChild(o), selected));
  inside = arrayfun(@(o) hasSelectedAncestor(o, selected), selected);
  selected = selected(~inside);
end
%=============================================================================
function tf = isChild(object)
  parent = get(object, 'Parent');
  tf = ~isempty(parent) && any(arrayfun(@(child) child == object, get(parent, 'Children')));
end
%=============================================================================
function tf = hasSelectedAncestor(object, selected)
  tf = false;
  parent = get(object, 'Parent');
  while ~isempty(parent) && isgraphics(parent) && ~isgraphics(parent, 'root')
    if any(arrayfun(@(o) o == parent, selected))
      tf = true;
      return;
    end
    parent = get(parent, 'Parent');
  end
end
%=============================================================================
function copied = keepCopies(selected)
  % the objects that can be copied, their records kept in the clipboard
  copied = selected(arrayfun(@isCopyable, selected));
  if isempty(copied)
    return;
  end
  entries = cell(1, numel(copied));
  for k = 1:numel(copied)
    target = 'figure';
    if isgraphics(get(copied(k), 'Parent'), 'axes') || isgraphics(get(copied(k), 'Parent'), 'polaraxes')
      target = 'axes';
    end
    entries{k} = struct('target', target, 'payload', {nelson.graphics.internal.graphicsPayload(copied(k))});
  end
  web_figure_clipboard('set', entries);
end
%=============================================================================
function tf = isCopyable(object)
  tf = ~any(strcmp(get(object, 'Type'), {'figure', 'legend', 'colorbar', 'datatip'}));
end
%=============================================================================
function [taken, added] = pasteCopies(f, selected)
  % taken: the pasted objects; added: what the undo takes away, the axes made for
  % them in place of the objects pasted in it
  entries = web_figure_clipboard('get');
  taken = gobjects(0);
  ax = [];
  made = false;
  for k = 1:numel(entries)
    parent = f;
    if strcmp(entries{k}.target, 'axes')
      if isempty(ax)
        [ax, made] = pasteAxes(f, selected);
      end
      parent = ax;
    end
    taken = [taken; nelson.graphics.internal.graphicsFromPayload(entries{k}.payload, parent)]; %#ok<AGROW>
  end
  added = taken;
  if made
    added = [added(arrayfun(@(o) ~isequal(get(o, 'Parent'), ax), added)); ax];
  end
end
%=============================================================================
function [ax, made] = pasteAxes(f, selected)
  % the selected axes, else the current axes, made when the figure has none
  made = false;
  ax = selected(arrayfun(@(o) isgraphics(o, 'axes') || isgraphics(o, 'polaraxes'), selected));
  if ~isempty(ax)
    ax = ax(1);
    return;
  end
  ax = get(f, 'CurrentAxes');
  if isempty(ax)
    ax = axes(f);
    made = true;
  end
end
