%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = web_figure_insert(f, ax, request)
  % An entry of the insert gallery of the figure window. 'state' reads what the
  % gallery shows; a label opens its text for editing; legend, colorbar and grids
  % toggle; an annotation is drawn from the dragged figure points; 'text' sets the
  % string of the text being edited; 'textat' finds the text under a figure point
  % for editing in place; 'place' moves or resizes an annotation, 'remove' deletes
  % it and 'select' selects it (or none). Each change returns the record the
  % figure history replays: 'history' undoes or redoes one.
  item = request.item;
  kind = itemKind(item);
  if strcmp(kind, 'state')
    result = galleryState(ax);
  elseif strcmp(kind, 'textat')
    result = textAt(f, request.x, request.y);
  elseif strcmp(kind, 'history')
    result = replay(request.record, request.operation);
  elseif any(strcmp(kind, {'place', 'remove', 'select'}))
    result = editAnnotation(f, kind, request);
  elseif any(strcmp(kind, {'text', 'annotation'}))
    result = insertInFigure(f, request);
  else
    result = insertInAxes(f, requireAxes(ax), item, kind);
  end
end
%=============================================================================
function result = insertInFigure(f, request)
  if strcmp(request.item, 'text')
    result = struct('record', setEditedText(f, request));
  else
    result = insertAnnotation(f, request);
  end
end
%=============================================================================
function result = insertInAxes(f, ax, item, kind)
  switch kind
    case 'label'
      result = insertLabel(f, ax, item);
    case 'light'
      result = struct('record', newRecord('object', item, ax, camlight(ax)));
    otherwise
      toggleAxesItem(ax, item);
      result = struct('record', newRecord('toggle', item, ax, ax));
  end
end
%=============================================================================
function record = newRecord(kind, item, parent, object)
  % parent: the axes or figure the item belongs to; before and after: the text a
  % 'text' record changes; props: the properties of a created object, kept while an
  % undo has deleted it
  record = struct('kind', kind, 'item', item, 'parent', handleNumber(parent), ...
    'handle', handleNumber(object), 'before', '', 'after', '', 'props', struct());
end
%=============================================================================
function number = handleNumber(object)
  number = -1;
  if ~isempty(object)
    number = nelson.graphics.internal.webGraphicsHandle(object, 'number');
  end
end
%=============================================================================
function result = replay(record, operation)
  % remap: [old new] when a redo makes a deleted object again under a new handle
  result = struct('record', record, 'remap', []);
  undo = strcmp(operation, 'undo');
  values = {record.after, record.before};
  value = values{1 + undo};
  switch record.kind
    case 'toggle'
      toggleAxesItem(nelson.graphics.internal.webGraphicsHandle(record.parent, 'object'), record.item);
    case 'text'
      set(nelson.graphics.internal.webGraphicsHandle(record.handle, 'object'), 'String', value);
    case 'place'
      setPosition(nelson.graphics.internal.webGraphicsHandle(record.handle, 'object'), value);
    case {'tips', 'brush', 'layout', 'move', 'props'}
      web_figure_history_apply(record, value);
    case 'objects'
      result = web_figure_objects('replay', record, undo);
    case 'removed'
      % the reverse of a creation: an undo makes the object again, a redo deletes it
      result = replayObject(result, ~undo);
    otherwise
      result = replayObject(result, undo);
  end
end
%=============================================================================
function result = replayObject(result, undo)
  % an undo deletes the created object and keeps its properties; a redo makes it again
  record = result.record;
  if undo
    object = nelson.graphics.internal.webGraphicsHandle(record.handle, 'object');
    result.record.props = createdProperties(object);
    delete(object);
  else
    number = handleNumber(createAgain(record));
    result.remap = [record.handle, number];
    result.record.handle = number;
  end
end
%=============================================================================
function props = createdProperties(object)
  names = {'X', 'Y', 'Position', 'String', 'Color', 'LineStyle', 'LineWidth', ...
    'FaceColor', 'EdgeColor', 'BackgroundColor', 'FontName', 'FontSize', 'FontWeight', ...
    'FontAngle', 'HeadStyle', 'Head1Style', 'Head2Style', 'Style', 'Visible', 'Tag'};
  props = struct();
  for k = 1:numel(names)
    if isprop(object, names{k})
      props.(names{k}) = get(object, names{k});
    end
  end
end
%=============================================================================
function object = createAgain(record)
  props = record.props;
  if strcmp(record.item, 'light')
    object = light(nelson.graphics.internal.webGraphicsHandle(record.parent, 'object'));
  elseif isfield(props, 'X')
    object = annotation(nelson.graphics.internal.webGraphicsHandle(record.parent, 'object'), record.item, ...
      props.X, props.Y);
    props = rmfield(props, {'X', 'Y'});
  else
    object = annotation(nelson.graphics.internal.webGraphicsHandle(record.parent, 'object'), record.item, ...
      props.Position);
  end
  names = fieldnames(props);
  for k = 1:numel(names)
    set(object, names{k}, props.(names{k}));
  end
end
%=============================================================================
function kind = itemKind(item)
  kind = 'axes';
  if any(strcmp(item, {'state', 'text', 'history', 'light', 'textat', 'place', 'remove', 'select'}))
    kind = item;
  elseif any(strcmp(item, {'textarrow', 'arrow', 'doublearrow', 'line', 'textbox', 'rectangle', 'ellipse'}))
    kind = 'annotation';
  elseif any(strcmp(item, {'title', 'subtitle', 'xlabel', 'ylabel', 'zlabel'}))
    kind = 'label';
  end
end
%=============================================================================
function ax = requireAxes(ax)
  if isempty(ax)
    error('Nelson:graphics:expectedAxes', 'Axes graphic object expected.');
  end
end
%=============================================================================
function toggleAxesItem(ax, item)
  toggles = struct('legend', @toggleLegend, 'colorbar', @toggleColorbar, ...
    'grid', @toggleAllGrids);
  if isfield(toggles, item)
    toggle = toggles.(item);
    toggle(ax);
  elseif any(strcmp(item, {'xgrid', 'ygrid', 'zgrid', 'rgrid', 'thetagrid'}))
    toggleGrid(ax, item);
  else
    error('Nelson:graphics:invalidAction', 'Unknown insert item.');
  end
end
%=============================================================================
function state = galleryState(ax)
  % kind: 'none', 'cartesian' or 'polar'; the flags mark what is already shown
  state = struct('kind', 'none', 'is3d', false, 'title', false, 'subtitle', false, ...
    'xlabel', false, 'ylabel', false, 'zlabel', false, 'legend', false, ...
    'colorbar', false, 'grid', false, 'xgrid', false, 'ygrid', false, 'zgrid', false, ...
    'rgrid', false, 'thetagrid', false, 'light', false);
  if isempty(ax) || ~isgraphics(ax)
    return;
  end
  if isa(ax, 'nelson.graphics.axis.PolarAxes')
    state = polarState(state, ax);
  else
    state = cartesianState(state, ax);
  end
  state.title = hasText(ax.Title);
  state.subtitle = isprop(ax, 'Subtitle') && hasText(ax.Subtitle);
  state.legend = isShown(ax, 'Legend');
  state.colorbar = isShown(ax, 'Colorbar');
end
%=============================================================================
function state = polarState(state, ax)
  state.kind = 'polar';
  state.rgrid = isOn(ax.RGrid);
  state.thetagrid = isOn(ax.ThetaGrid);
  state.grid = state.rgrid && state.thetagrid;
end
%=============================================================================
function state = cartesianState(state, ax)
  state.kind = 'cartesian';
  state.is3d = ~is2D(ax);
  state.xlabel = hasText(ax.XLabel);
  state.ylabel = hasText(ax.YLabel);
  state.zlabel = hasText(ax.ZLabel);
  state.xgrid = isOn(ax.XGrid);
  state.ygrid = isOn(ax.YGrid);
  state.zgrid = isOn(ax.ZGrid);
  state.grid = state.xgrid && state.ygrid && (~state.is3d || state.zgrid);
  state.light = ~isempty(findobj(ax, 'Type', 'light'));
end
%=============================================================================
function tf = isOn(value)
  tf = strcmp(char(value), 'on');
end
%=============================================================================
function tf = hasText(label)
  tf = ~isempty(label) && isgraphics(label) && ~isempty(label.String);
end
%=============================================================================
function tf = isShown(ax, name)
  % a visible legend or colorbar of the axes
  decoration = get(ax, name);
  tf = ~isempty(decoration) && isgraphics(decoration) && isOn(get(decoration, 'Visible'));
end
%=============================================================================
function edit = insertLabel(f, ax, item)
  % the label takes a placeholder when it has no text yet, then opens for editing
  placeholders = struct('title', 'Title', 'subtitle', 'Subtitle', 'xlabel', 'X Label', ...
    'ylabel', 'Y Label', 'zlabel', 'Z Label');
  names = struct('title', 'Title', 'subtitle', 'Subtitle', 'xlabel', 'XLabel', ...
    'ylabel', 'YLabel', 'zlabel', 'ZLabel');
  label = get(ax, names.(item));
  record = newRecord('text', item, ax, label);
  record.before = get(label, 'String');
  if isempty(record.before)
    set(label, 'String', placeholders.(item));
  end
  record.after = get(label, 'String');
  edit = editTarget(f, label);
  edit.record = record;
end
%=============================================================================
function edit = editTarget(f, object)
  % the text to edit and its box in figure fractions from the bottom left corner
  drawnow();
  box = textBox(f, object);
  text = object.String;
  if iscell(text)
    text = strjoin(text, newline);
  end
  edit = struct('edit', struct('handle', nelson.graphics.internal.webGraphicsHandle(object, 'number'), ...
    'text', char(text), 'box', box, 'fontSize', object.FontSize));
end
%=============================================================================
function box = textBox(f, object)
  figurePosition = getpixelposition(f);
  units = get(object, 'Units');
  set(object, 'Units', 'pixels');
  if strcmp(get(object, 'Type'), 'text')
    extent = get(object, 'Extent');
    axesPosition = getpixelposition(ancestor(object, 'axes'), true);
    pixels = [axesPosition(1:2) + extent(1:2), extent(3:4)];
  elseif isprop(object, 'X')
    % the text of an arrow sits at its tail, as it is drawn
    set(object, 'Units', units);
    box = nelson.graphics.internal.textArrowBox(object);
    if isempty(box)
      box = emptyTailBox(object, figurePosition);
    end
    return;
  else
    pixels = get(object, 'Position');
  end
  set(object, 'Units', units);
  box = pixels ./ [figurePosition(3:4), figurePosition(3:4)];
end
%=============================================================================
function box = emptyTailBox(arrow, figurePosition)
  % an arrow without text: a box of one line at its tail, for the text to come
  units = get(arrow, 'Units');
  set(arrow, 'Units', 'normalized');
  x = get(arrow, 'X');
  y = get(arrow, 'Y');
  set(arrow, 'Units', units);
  width = 40;
  height = 1.15 * get(arrow, 'FontSize') * 4 / 3;
  pixels = [x(1) * figurePosition(3) - width / 2, y(1) * figurePosition(4) - height / 2, ...
    width, height];
  box = pixels ./ [figurePosition(3:4), figurePosition(3:4)];
end
%=============================================================================
function result = textAt(f, x, y)
  % the text under the figure point (x, y), in fractions from the bottom left
  % corner: an annotation first, then the labels of the axes; none gives an empty
  % result
  result = struct();
  for object = textCandidates(f)
    box = textBox(f, object{1});
    pad = 0.01;
    if x >= box(1) - pad && x <= box(1) + box(3) + pad && ...
        y >= box(2) - pad && y <= box(2) + box(4) + pad
      result = editTarget(f, object{1});
      return;
    end
  end
end
%=============================================================================
function candidates = textCandidates(f)
  shapes = [findall(f, 'Type', 'textboxshape'); findall(f, 'Type', 'textarrowshape')];
  axesList = [findall(f, 'Type', 'axes'); findall(f, 'Type', 'polaraxes')];
  labels = arrayfun(@axesLabels, reshape(axesList, 1, []), 'UniformOutput', false);
  candidates = [num2cell(reshape(shapes, 1, [])), labels{:}];
end
%=============================================================================
function labels = axesLabels(ax)
  % the visible labels of an axes that have a text
  names = {'Title', 'Subtitle', 'XLabel', 'YLabel', 'ZLabel'};
  names = names(cellfun(@(name) isprop(ax, name), names));
  labels = cellfun(@(name) get(ax, name), names, 'UniformOutput', false);
  labels = labels(cellfun(@(label) hasText(label) && isOn(get(label, 'Visible')), labels));
end
%=============================================================================
function toggleLegend(ax)
  if isShown(ax, 'Legend')
    legend(ax, 'off');
  else
    legend(ax, 'show');
  end
end
%=============================================================================
function toggleColorbar(ax)
  if isShown(ax, 'Colorbar')
    colorbar(ax, 'off');
  else
    colorbar(ax);
  end
end
%=============================================================================
function toggleAllGrids(ax)
  state = galleryState(ax);
  if state.grid
    value = 'off';
  else
    value = 'on';
  end
  if strcmp(state.kind, 'polar')
    set(ax, 'RGrid', value, 'ThetaGrid', value);
  else
    grid(ax, value);
  end
end
%=============================================================================
function toggleGrid(ax, item)
  names = struct('xgrid', 'XGrid', 'ygrid', 'YGrid', 'zgrid', 'ZGrid', 'rgrid', 'RGrid', ...
    'thetagrid', 'ThetaGrid');
  name = names.(item);
  if isOn(get(ax, name))
    set(ax, name, 'off');
  else
    set(ax, name, 'on');
  end
end
%=============================================================================
function result = insertAnnotation(f, request)
  % x and y: the dragged points in figure fractions from the bottom left corner;
  % a click without a drag gives a default size
  x = reshape(double(request.x), 1, []);
  y = reshape(double(request.y), 1, []);
  if abs(x(2) - x(1)) < 0.01 && abs(y(2) - y(1)) < 0.01
    x(2) = x(1) + 0.2;
    y(2) = y(1) - 0.1;
  end
  x = min(max(x, 0), 1);
  y = min(max(y, 0), 1);
  result = struct();
  switch request.item
    case {'textarrow', 'arrow', 'doublearrow', 'line'}
      shape = annotation(f, request.item, x, y);
    otherwise
      position = [min(x), min(y), abs(x(2) - x(1)), abs(y(2) - y(1))];
      shape = annotation(f, request.item, position);
  end
  if any(strcmp(request.item, {'textarrow', 'textbox'}))
    result = editTarget(f, shape);
  end
  result.record = newRecord('object', request.item, f, shape);
end
%=============================================================================
function result = editAnnotation(f, kind, request)
  result = struct();
  if strcmp(kind, 'select')
    selectAnnotation(f, request.handle);
    return;
  end
  shape = annotationTarget(f, request.handle);
  if strcmp(kind, 'remove')
    % the record keeps what makes the annotation again on undo
    record = newRecord('removed', annotationItem(shape), f, shape);
    record.props = createdProperties(shape);
    delete(shape);
  else
    % position: [x y w h] in figure fractions from the bottom left corner; a line
    % goes from (x, y) to (x + w, y + h)
    record = newRecord('place', 'place', f, shape);
    record.before = getPosition(shape);
    setPosition(shape, reshape(double(request.position), 1, 4));
    record.after = getPosition(shape);
  end
  result.record = record;
end
%=============================================================================
function selectAnnotation(f, handle)
  % Selected 'on' for the annotation, 'off' for the others of the figure; 0
  % selects none
  target = [];
  if handle > 0
    target = annotationTarget(f, handle);
  end
  shapes = findall(f, '-regexp', 'Type', 'shape$');
  for k = 1:numel(shapes)
    if ~isequal(shapes(k), target) && strcmp(get(shapes(k), 'Selected'), 'on')
      set(shapes(k), 'Selected', 'off');
    end
  end
  if ~isempty(target)
    set(target, 'Selected', 'on');
  end
end
%=============================================================================
function shape = annotationTarget(f, handle)
  shape = nelson.graphics.internal.webGraphicsHandle(handle, 'object');
  if ~isgraphics(shape) || ~isequal(ancestor(shape, 'figure'), f) || ...
      ~endsWith(get(shape, 'Type'), 'shape')
    error('Nelson:graphics:invalidTarget', 'Object belongs to another figure.');
  end
end
%=============================================================================
function item = annotationItem(shape)
  % the annotation type that makes the shape again: textboxshape gives textbox,
  % doubleendarrowshape gives doublearrow
  item = strrep(erase(get(shape, 'Type'), 'shape'), 'doubleend', 'double');
end
%=============================================================================
function position = getPosition(shape)
  units = get(shape, 'Units');
  set(shape, 'Units', 'normalized');
  position = get(shape, 'Position');
  set(shape, 'Units', units);
end
%=============================================================================
function setPosition(shape, position)
  units = get(shape, 'Units');
  set(shape, 'Units', 'normalized');
  set(shape, 'Position', position);
  set(shape, 'Units', units);
end
%=============================================================================
function record = setEditedText(f, request)
  object = nelson.graphics.internal.webGraphicsHandle(request.handle, 'object');
  if ~isgraphics(object) || ~isequal(ancestor(object, 'figure'), f) || ~isprop(object, 'String')
    error('Nelson:graphics:invalidTarget', 'Object belongs to another figure.');
  end
  text = request.text;
  if contains(text, newline)
    text = strsplit(text, newline);
  end
  record = newRecord('text', 'text', [], object);
  record.before = get(object, 'String');
  set(object, 'String', text);
  record.after = get(object, 'String');
end
%=============================================================================
