%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = web_figure_objects(operation, varargin)
  % The objects plot edit takes away or adds, as one undo step. 'remove' (f, objects,
  % item) records each object, its parent and its place among the children of the
  % parent, deletes it and returns the history record; 'added' (f, objects, item)
  % records objects just made. 'replay' (record, undo) makes the recorded objects
  % again or deletes them, and returns the record with the remap [old new] of the
  % handles made again. A 'delete' or 'cut' record makes them again on undo, a
  % 'paste' record deletes them on undo. A legend or a colorbar is made again for its
  % axes, with the properties it had.
  switch operation
    case 'remove'
      [f, objects, item] = varargin{:};
      entries = entriesOf(withDecorations(objects));
      entries = removeEntries(entries);
      result = newRecord(f, item, entries);
    case 'added'
      [f, objects, item] = varargin{:};
      result = newRecord(f, item, entriesOf(objects));
    otherwise
      [record, undo] = varargin{:};
      result = replay(record, undo);
  end
end
%=============================================================================
function record = newRecord(f, item, entries)
  record = struct('kind', 'objects', 'item', item, 'parent', ...
    nelson.graphics.internal.webGraphicsHandle(f, 'number'), 'handle', -1, 'before', '', 'after', '', ...
    'props', struct('entries', {entries}));
end
%=============================================================================
function objects = withDecorations(objects)
  % deleting axes deletes their legend and colorbar, which an undo makes again
  objects = objects(:);
  for k = 1:numel(objects)
    for name = {'Legend', 'Colorbar'}
      if isprop(objects(k), name{1})
        decoration = get(objects(k), name{1});
        if ~isempty(decoration) && isgraphics(decoration) && ...
            ~any(arrayfun(@(o) o == decoration, objects))
          objects(end + 1) = decoration; %#ok<AGROW>
        end
      end
    end
  end
end
%=============================================================================
function entries = entriesOf(objects)
  entries = cell(1, numel(objects));
  for k = 1:numel(objects)
    parent = get(objects(k), 'Parent');
    entries{k} = struct('handle', nelson.graphics.internal.webGraphicsHandle(objects(k), 'number'), ...
      'parent', nelson.graphics.internal.webGraphicsHandle(parent, 'number'), ...
      'index', childIndex(parent, objects(k)), 'payload', {{}}, 'axes', -1, 'tree', []);
    owner = decoratedAxes(objects(k));
    if ~isempty(owner)
      entries{k}.axes = nelson.graphics.internal.webGraphicsHandle(owner, 'number');
    end
  end
end
%=============================================================================
function numbers = treeOf(object)
  % the handle numbers of an object and of all the objects inside it, depth first
  numbers = nelson.graphics.internal.webGraphicsHandle(object, 'number');
  children = get(object, 'Children');
  for k = 1:numel(children)
    numbers = [numbers; treeOf(children(k))]; %#ok<AGROW>
  end
end
%=============================================================================
function object = liveObject(number)
  % the object of a handle number, empty once deleted
  try
    object = nelson.graphics.internal.webGraphicsHandle(number, 'object');
  catch
    object = [];
  end
  if ~isempty(object) && ~isgraphics(object)
    object = [];
  end
end
%=============================================================================
function index = childIndex(parent, object)
  index = find(arrayfun(@(child) child == object, get(parent, 'Children')), 1);
  if isempty(index)
    index = 1;
  end
end
%=============================================================================
function result = replay(record, undo)
  result = struct('record', record, 'remap', zeros(0, 2));
  restore = xor(undo, strcmp(record.item, 'paste'));
  entries = record.props.entries;
  if restore
    [entries, result.remap] = restoreEntries(entries);
  else
    entries = removeEntries(entries);
  end
  result.record.props.entries = entries;
end
%=============================================================================
function entries = removeEntries(entries)
  % keeps the record of each live object, then deletes it
  for k = 1:numel(entries)
    object = liveObject(entries{k}.handle);
    if isempty(object)
      continue;
    end
    parent = get(object, 'Parent');
    entries{k}.index = childIndex(parent, object);
    if entries{k}.axes >= 0
      entries{k}.payload = decorationProperties(object);
    else
      entries{k}.payload = nelson.graphics.internal.graphicsPayload(object);
      entries{k}.tree = treeOf(object);
    end
  end
  for k = 1:numel(entries)
    object = liveObject(entries{k}.handle);
    if ~isempty(object)
      delete(object);
    end
  end
end
%=============================================================================
function [entries, remap] = restoreEntries(entries)
  % makes each object again in its parent, at its place among the children; the
  % first places first, so that each lands where it was
  remap = zeros(0, 2);
  % the other objects first, by place, then the legends and colorbars of their axes
  decorations = cellfun(@(e) e.axes >= 0, entries);
  [~, order] = sortrows([decorations(:), cellfun(@(e) e.index, entries(:))]);
  for k = order'
    entry = entries{k};
    if entry.axes >= 0 && ~isempty(remap) && any(remap(:, 1) == entry.axes)
      entry.axes = remap(find(remap(:, 1) == entry.axes, 1), 2);
      entries{k}.axes = entry.axes;
    end
    [object, inside] = restoreEntry(entry);
    if isempty(object)
      continue;
    end
    remap = [remap; inside]; %#ok<AGROW>
    number = nelson.graphics.internal.webGraphicsHandle(object, 'number');
    remap(end + 1, :) = [entry.handle, number]; %#ok<AGROW>
    entries{k}.handle = number;
  end
end
%=============================================================================
function [object, inside] = restoreEntry(entry)
  % the object made again, and the remap of the objects inside it
  object = [];
  inside = zeros(0, 2);
  parent = liveObject(entry.parent);
  if isempty(entry.payload) || isempty(parent)
    return;
  end
  if entry.axes >= 0
    object = makeDecoration(liveObject(entry.axes), entry.payload);
    return;
  end
  object = nelson.graphics.internal.graphicsFromPayload(entry.payload, parent);
  placeChild(parent, object, entry.index);
  figure = ancestor(parent, 'figure');
  if isgraphics(object, 'axes') && isempty(get(figure, 'CurrentAxes'))
    set(figure, 'CurrentAxes', object);
  end
  % the objects inside are made again too, in the same order
  tree = treeOf(object);
  if numel(tree) == numel(entry.tree) && numel(tree) > 1
    inside = [entry.tree(2:end), tree(2:end)];
  end
end
%=============================================================================
function ax = decoratedAxes(object)
  % the axes a legend or a colorbar belongs to
  ax = [];
  names = struct('legend', 'Legend', 'colorbar', 'Colorbar');
  type = get(object, 'Type');
  if ~isfield(names, type)
    return;
  end
  candidates = findall(ancestor(object, 'figure'), '-property', names.(type));
  for k = 1:numel(candidates)
    if isequal(get(candidates(k), names.(type)), object)
      ax = candidates(k);
      return;
    end
  end
end
%=============================================================================
function props = decorationProperties(object)
  % the type, then the values a legend or a colorbar takes again: those set by hand
  % (a property whose mode is 'auto' is left to its rule), the position only when no
  % location places it
  props = struct('Type', get(object, 'Type'));
  skipped = {'Parent', 'Children', 'Type', 'BeingDeleted', 'Selected', 'Position', ...
    'Units', 'Location', 'UIContextMenu', 'ContextMenu'};
  names = properties(object);
  for k = 1:numel(names)
    name = names{k};
    value = get(object, name);
    if any(strcmp(name, skipped)) || isGraphicsValue(value)
      continue;
    end
    mode = [name, 'Mode'];
    if isprop(object, mode) && strcmp(char(get(object, mode)), 'auto')
      continue;
    end
    props.(name) = value;
  end
  props.Location = char(get(object, 'Location'));
  if any(strcmp(props.Location, {'none', 'manual'}))
    props.Units = char(get(object, 'Units'));
    props.Position = get(object, 'Position');
  end
end
%=============================================================================
function tf = isGraphicsValue(value)
  tf = isa(value, 'handle') || isa(value, 'function_handle') || ...
    (~isempty(value) && ~ischar(value) && ~isstring(value) && ~iscell(value) && ...
    ~isstruct(value) && all(isgraphics(value(:))));
end
%=============================================================================
function object = makeDecoration(ax, props)
  object = [];
  if isempty(ax)
    return;
  end
  if strcmp(props.Type, 'legend')
    object = legend(ax);
  else
    object = colorbar(ax);
  end
  props = rmfield(props, 'Type');
  names = fieldnames(props);
  for k = 1:numel(names)
    try
      set(object, names{k}, props.(names{k}));
    catch
      % a value the object computes cannot be set back
    end
  end
end
%=============================================================================
function placeChild(parent, object, index)
  children = get(parent, 'Children');
  others = children(~arrayfun(@(child) child == object, children));
  index = min(max(index, 1), numel(others) + 1);
  try
    set(parent, 'Children', [others(1:index - 1); object; others(index:end)]);
  catch
    % a parent whose children cannot be ordered keeps the object on top
  end
end
