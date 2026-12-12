%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = webFigureHistory(f, operation, varargin)
  % commit takes the snapshot before the change, a group merging the steps of one
  % gesture, and for an insertion the record of what it changed outside the view
  % snapshot, replayed on undo and redo
  if strcmp(operation, 'begin')
    result = nelson.graphics.internal.webFigureState(nelson.graphics.internal.webGraphicsHandle(f, 'number'));
    result = rmfield(result, {'canUndo', 'canRedo', 'currentAxes'});
    return;
  end
  history = nelson.graphics.internal.webFigureHistoryData(f);
  if isempty(history)
    history = struct('undo', {{}}, 'redo', {{}});
  end
  result = struct('canUndo', ~isempty(history.undo), 'canRedo', ~isempty(history.redo));
  switch operation
    case 'status'
      return;
    case 'commit'
      history = commitEntry(f, history, varargin{:});
    case {'undo', 'redo'}
      history = stepEntry(f, history, operation);
    otherwise
      error('Nelson:graphics:invalidHistory', 'Unknown history operation.');
  end
  nelson.graphics.internal.webFigureHistoryData(f, history);
end

function history = commitEntry(f, history, before, group, record)
  records = {};
  if nargin > 4
    records = {record};
  end
  after = nelson.graphics.internal.webFigureHistory(f, 'begin');
  if isequal(before, after) && isempty(records)
    return;
  end
  entry = struct('before', before, 'after', after, 'group', group, 'records', {records});
  if ~isempty(group) && ~isempty(history.undo) && strcmp(history.undo{end}.group, group)
    entry.before = history.undo{end}.before;
    entry.records = [entryRecords(history.undo{end}), records];
    history.undo(end) = [];
  end
  history.undo{end + 1} = entry;
  history.undo = history.undo(max(1, end - 49):end);
  history.redo = {};
end

function history = stepEntry(f, history, operation)
  if isempty(history.(operation))
    return;
  end
  entry = history.(operation){end};
  current = nelson.graphics.internal.webFigureHistory(f, 'begin');
  if strcmp(operation, 'undo')
    desired = entry.before; previous = entry.after; opposite = 'redo';
  else
    desired = entry.after; previous = entry.before; opposite = 'undo';
  end
  if ~isequal(topology(current), topology(previous))
    nelson.graphics.internal.webFigureHistoryData(f, []);
    error('Nelson:graphics:historyChanged', 'Figure objects changed; view history was cleared.');
  end
  history.(operation)(end) = [];
  if isempty(entryRecords(entry))
    try
      web_figure_restore_snapshot(f, desired, previous);
    catch failure
      web_figure_restore_snapshot(f, current, desired);
      rethrow(failure);
    end
  else
    [entry, history] = replayRecords(f, entry, operation, history);
  end
  history.(opposite){end + 1} = entry;
end

function records = entryRecords(entry)
  records = {};
  if isfield(entry, 'records')
    records = entry.records;
  end
end

function [entry, history] = replayRecords(f, entry, operation, history)
  % an undo replays the records last first; a redo that makes an object again
  % gives it a new handle, which the rest of the history takes
  order = 1:numel(entry.records);
  if strcmp(operation, 'undo')
    order = fliplr(order);
  end
  for index = order
    replayed = web_figure_insert(f, [], struct('item', 'history', ...
      'operation', operation, 'record', entry.records{index}));
    entry.records{index} = replayed.record;
    for row = 1:size(replayed.remap, 1)
      remap = replayed.remap(row, :);
      entry = remapEntry(entry, remap);
      history.undo = cellfun(@(e) remapEntry(e, remap), history.undo, 'UniformOutput', false);
      history.redo = cellfun(@(e) remapEntry(e, remap), history.redo, 'UniformOutput', false);
    end
  end
end

function entry = remapEntry(entry, remap)
  % an object made again under a new handle: the snapshots and the records that
  % name it take the new one
  entry.before = remapState(entry.before, remap);
  entry.after = remapState(entry.after, remap);
  records = entryRecords(entry);
  for index = 1:numel(records)
    records{index} = remapValue(records{index}, remap);
  end
  entry.records = records;
end

function state = remapState(state, remap)
  for axisIndex = 1:numel(state.axes)
    if state.axes{axisIndex}.handle == remap(1)
      state.axes{axisIndex}.handle = remap(2);
    end
    objects = state.axes{axisIndex}.objects;
    for objectIndex = 1:numel(objects)
      if objects{objectIndex}.handle == remap(1)
        state.axes{axisIndex}.objects{objectIndex}.handle = remap(2);
      end
    end
  end
end

function value = remapValue(value, remap)
  % the 'handle' and 'parent' numbers of a record, of its states and of its entries;
  % the records of objects (payload) name no handle
  if iscell(value)
    for k = 1:numel(value)
      value{k} = remapValue(value{k}, remap);
    end
  elseif isstruct(value)
    names = fieldnames(value);
    names = names(~strcmp(names, 'payload'));
    for n = 1:numel(names)
      for k = 1:numel(value)
        value(k).(names{n}) = remapField(names{n}, value(k).(names{n}), remap);
      end
    end
  end
end

function field = remapField(name, field, remap)
  if any(strcmp(name, {'handle', 'parent'})) && isnumeric(field) && isscalar(field)
    if field == remap(1)
      field = remap(2);
    end
  elseif iscell(field) || isstruct(field)
    field = remapValue(field, remap);
  end
end

function handles = topology(state)
  handles = state.handle;
  for axis = state.axes
    handles(end + 1) = axis{1}.handle;
    for object = axis{1}.objects
      handles(end + 1) = object{1}.handle;
    end
  end
end
