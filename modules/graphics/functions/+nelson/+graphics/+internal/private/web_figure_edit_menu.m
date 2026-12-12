%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = web_figure_edit_menu(f, request)
  % The context menu of the plot edit mode. With request.item 'menu', a right click
  % at (x, y) (figure pixels from the bottom left) selects the object under it,
  % unless it is selected already, and the answer is a JSON text,
  % {"items":[...],"ops":[...]}: the entries the reference shows for the type of
  % that object (or of the figure), items as menus with a handle that is the index
  % of their op. With item 'menuop', request.op is applied to the selected objects
  % and the history record of the properties it changed is returned (empty without
  % a change): 'set' gives the properties of op.values, 'colormap' a colormap by
  % name, 'legend' shows or hides the legend of an axes, 'clear' takes the
  % children of an axes away, 'inspect' shows the properties.
  switch request.item
    case 'menu'
      result = menuAt(f, request);
    case 'menuop'
      result = applyOp(f, request.op);
    otherwise
      error('Nelson:graphics:unknownEditAction', 'Unknown plot edit action.');
  end
end
%=============================================================================
function response = menuAt(f, request)
  target = hittest(f, [request.x, request.y]);
  if isempty(target) || ~isgraphics(target)
    target = f;
  end
  if ~strcmp(char(get(target, 'Selected')), 'on')
    if isequal(target, f)
      web_figure_edit(f, struct('item', 'select', 'x', request.x, 'y', request.y));
    else
      deselectOthers(f, target);
    end
  end
  [items, ops] = flatten(menuOf(target), {});
  response = jsonencode(struct('items', {items}, 'ops', {ops}));
end
%=============================================================================
function deselectOthers(f, target)
  selected = findall(f, 'Selected', 'on');
  for k = 1:numel(selected)
    if ~isequal(selected(k), target)
      set(selected(k), 'Selected', 'off');
    end
  end
  set(target, 'Selected', 'on');
  set(f, 'CurrentObject', target);
  recorded = gobjects(0);
  if isappdata(f, 'PlotEditSelection')
    recorded = getappdata(f, 'PlotEditSelection');
  end
  recorded = [recorded(:); target];
  setappdata(f, 'PlotEditSelection', recorded(isgraphics(recorded)));
end
%=============================================================================
function nodes = menuOf(target)
  % the entries for one type, as the reference lists them
  clip = {action('Cut', 'edit', 'cut'), action('Copy', 'edit', 'copy'), ...
    action('Paste', 'edit', 'paste'), action('Delete', 'edit', 'delete')};
  switch char(get(target, 'Type'))
    case 'figure'
      nodes = figureEntries(target);
    case 'axes'
      nodes = axesEntries(target, clip);
    case 'legend'
      nodes = legendEntries(target, clip);
    case 'colorbar'
      nodes = [clip(4), {separated(enumEntry(target, 'Location', 'Location', ...
        colorbarLocations()))}, {colormapEntry()}];
    case {'text', 'textboxshape', 'textarrowshape'}
      nodes = textEntries(target, clip);
    case {'arrowshape', 'doubleendarrowshape', 'lineshape'}
      nodes = [clip, {separated(colorEntry(target, 'Color...', 'Color'))}, ...
        {widthEntry(target)}, {lineStyleEntry(target)}];
      if ~isgraphics(target, 'lineshape')
        nodes = [nodes, headEntries(target)];
      end
    case {'rectangleshape', 'ellipseshape'}
      nodes = [clip, {separated(colorEntry(target, 'Face Color...', 'FaceColor'))}, ...
        {colorEntry(target, 'Edge Color...', 'Color')}, {widthEntry(target)}, ...
        {lineStyleEntry(target)}];
    otherwise
      nodes = [clip, chartEntries(target)];
  end
  if ~isgraphics(target, 'figure')
    nodes = [nodes, {separated(action('Open Property Inspector', 'inspect', ''))}];
  end
end
%=============================================================================
function nodes = figureEntries(f)
  nodes = {action('Paste', 'edit', 'paste'), separated(colorEntry(f, 'Color...', 'Color')), ...
    action('Close Figure', 'close', ''), ...
    separated(action('Open Property Inspector', 'inspect', ''))};
end
%=============================================================================
function nodes = axesEntries(ax, clip)
  legendText = 'Show Legend';
  if ~isempty(get(ax, 'Legend')) && isgraphics(get(ax, 'Legend'))
    legendText = 'Hide Legend';
  end
  nodes = [clip(1:3), {action('Clear Axes', 'clear', '')}, clip(4), ...
    {separated(action(legendText, 'legend', ''))}, ...
    {toggleEntry(ax, 'Grid', {'XGrid', 'YGrid', 'ZGrid'})}, ...
    {colorEntry(ax, 'Color...', 'Color')}, {fontEntry(ax)}, {widthEntry(ax)}];
end
%=============================================================================
function nodes = legendEntries(lg, clip)
  nodes = [clip(4), {separated(colorEntry(lg, 'Color...', 'Color'))}, ...
    {colorEntry(lg, 'Edge Color...', 'EdgeColor')}, {widthEntry(lg)}, ...
    {fontEntry(lg)}, {interpreterEntry(lg)}, ...
    {enumEntry(lg, 'Location', 'Location', legendLocations())}, ...
    {enumEntry(lg, 'Orientation', 'Orientation', ...
    {'Vertical', 'vertical'; 'Horizontal', 'horizontal'})}];
end
%=============================================================================
function nodes = textEntries(target, clip)
  nodes = [clip, {separated(action('Edit', 'text', ...
    strjoin(cellstr(get(target, 'String')), newline)))}];
  switch char(get(target, 'Type'))
    case 'text'
      nodes = [nodes, {colorEntry(target, 'Text Color...', 'Color')}, ...
        {colorEntry(target, 'Background Color...', 'BackgroundColor')}, ...
        {colorEntry(target, 'Edge Color...', 'EdgeColor')}];
    case 'textboxshape'
      nodes = [nodes, {colorEntry(target, 'Text Color...', 'Color')}, ...
        {colorEntry(target, 'Background Color...', 'BackgroundColor')}, ...
        {colorEntry(target, 'Edge Color...', 'EdgeColor')}, ...
        {toggleEntry(target, 'Fit Box to Text', {'FitBoxToText'})}];
    otherwise
      nodes = [nodes, {colorEntry(target, 'Color...', 'Color')}, ...
        {colorEntry(target, 'Text Color...', 'TextColor')}];
  end
  nodes = [nodes, {fontEntry(target)}, {interpreterEntry(target)}, {widthEntry(target)}, ...
    {lineStyleEntry(target)}];
  if isgraphics(target, 'textarrowshape')
    nodes = [nodes, headEntries(target)];
  end
end
%=============================================================================
function node = widthEntry(target)
  node = numberEntry(target, 'Line Width', 'LineWidth', [0.5, 1:12], '%1.1f');
end
%=============================================================================
function nodes = chartEntries(chart)
  % a chart: the color, line and marker entries of the properties it has
  nodes = {};
  if isprop(chart, 'FaceColor')
    nodes{end + 1} = colorEntry(chart, 'Face Color...', 'FaceColor');
  end
  if isprop(chart, 'EdgeColor')
    nodes{end + 1} = colorEntry(chart, 'Edge Color...', 'EdgeColor');
  end
  if isprop(chart, 'Color')
    nodes{end + 1} = colorEntry(chart, 'Color...', 'Color');
  end
  if isprop(chart, 'LineWidth')
    nodes{end + 1} = widthEntry(chart);
  end
  if isprop(chart, 'LineStyle')
    nodes{end + 1} = lineStyleEntry(chart);
  end
  if isprop(chart, 'BarWidth')
    nodes{end + 1} = numberEntry(chart, 'Bar Width', 'BarWidth', 0.2:0.1:1, '%1.1f');
  end
  if isprop(chart, 'BarLayout')
    nodes{end + 1} = enumEntry(chart, 'Bar Layout', 'BarLayout', ...
      {'Grouped', 'grouped'; 'Stacked', 'stacked'});
  end
  if isprop(chart, 'Marker')
    nodes{end + 1} = enumEntry(chart, 'Marker', 'Marker', markers());
  end
  if isprop(chart, 'MarkerSize')
    nodes{end + 1} = numberEntry(chart, 'Marker Size', 'MarkerSize', ...
      [2, 4, 5, 6, 7, 8, 10, 12, 18, 24, 48], '%1.0f');
  end
  if isprop(chart, 'MarkerFaceColor') && ~isprop(chart, 'MarkerSize')
    nodes{end + 1} = colorEntry(chart, 'Marker Face Color...', 'MarkerFaceColor');
    nodes{end + 1} = colorEntry(chart, 'Marker Edge Color...', 'MarkerEdgeColor');
  end
  if ~isempty(nodes)
    nodes{1} = separated(nodes{1});
  end
end
%=============================================================================
function nodes = headEntries(arrow)
  heads = {'None', 'none'; 'Plain', 'plain'; 'V-Back', 'vback2'; 'C-Back', 'cback2'; ...
    'Diamond', 'diamond'; 'Deltoid', 'deltoid'};
  sizes = [6, 8, 10, 12, 15, 20, 25, 30, 40];
  if isprop(arrow, 'HeadStyle')
    nodes = {enumEntry(arrow, 'Head Style', 'HeadStyle', heads), ...
      numberEntry(arrow, 'Head Size', {'HeadLength', 'HeadWidth'}, sizes, '%1.0f')};
  else
    nodes = {enumEntry(arrow, 'Head Style', {'Head1Style', 'Head2Style'}, heads), ...
      numberEntry(arrow, 'Head Size', {'Head1Length', 'Head1Width', 'Head2Length', ...
      'Head2Width'}, sizes, '%1.0f')};
  end
end
%=============================================================================
function node = action(text, kind, value)
  node = struct('text', text, 'op', struct('kind', kind, 'value', value));
end
%=============================================================================
function node = separated(node)
  node.separator = true;
end
%=============================================================================
function node = setEntry(text, properties, value, checked)
  % an entry giving each of properties one value
  names = cellstr(properties);
  values = struct();
  for k = 1:numel(names)
    values.(names{k}) = value;
  end
  node = struct('text', text, 'op', struct('kind', 'set', 'values', values));
  if checked
    node.checked = true;
  end
end
%=============================================================================
function node = numberEntry(target, text, properties, values, format)
  names = cellstr(properties);
  current = get(target, names{1});
  children = cell(1, numel(values));
  for k = 1:numel(values)
    children{k} = setEntry(strtrim(sprintf(format, values(k))), properties, values(k), ...
      isnumeric(current) && isscalar(current) && abs(current - values(k)) < 1e-9);
  end
  node = struct('text', text, 'children', {children});
end
%=============================================================================
function node = enumEntry(target, text, properties, choices)
  % choices: {label, value; ...}
  names = cellstr(properties);
  current = char(get(target, names{1}));
  children = cell(1, size(choices, 1));
  for k = 1:size(choices, 1)
    children{k} = setEntry(choices{k, 1}, properties, choices{k, 2}, ...
      strcmpi(current, choices{k, 2}));
  end
  node = struct('text', text, 'children', {children});
end
%=============================================================================
function node = toggleEntry(target, text, properties)
  on = strcmp(char(get(target, properties{1})), 'on');
  states = {'on', 'off'};
  node = setEntry(text, properties, states{1 + on}, on);
end
%=============================================================================
function node = lineStyleEntry(target)
  node = enumEntry(target, 'Line Style', 'LineStyle', {'solid', '-'; 'dash', '--'; ...
    'dot', ':'; 'dash-dot', '-.'; 'none', 'none'});
end
%=============================================================================
function node = interpreterEntry(target)
  node = enumEntry(target, 'Interpreter', 'Interpreter', {'latex', 'latex'; 'tex', 'tex'; ...
    'none', 'none'});
end
%=============================================================================
function node = colorEntry(target, text, property)
  % the page asks for the color, starting from the current one
  current = get(target, property);
  hex = '';
  if isnumeric(current) && numel(current) == 3
    hex = sprintf('#%02x%02x%02x', round(255 * current(:)'));
  end
  node = struct('text', text, 'op', struct('kind', 'color', 'property', property, ...
    'value', hex));
end
%=============================================================================
function node = fontEntry(target)
  % the page asks for the font, starting from the current one
  font = struct('FontName', char(get(target, 'FontName')), 'FontSize', ...
    get(target, 'FontSize'), 'FontWeight', char(get(target, 'FontWeight')), ...
    'FontAngle', char(get(target, 'FontAngle')));
  node = struct('text', 'Font...', 'op', struct('kind', 'font', 'value', font));
end
%=============================================================================
function node = colormapEntry()
  names = {'parula', 'jet', 'hsv', 'hot', 'cool', 'spring', 'summer', 'autumn', ...
    'winter', 'gray', 'bone', 'copper', 'pink', 'lines', 'colorcube', 'prism', ...
    'flag', 'white'};
  children = cell(1, numel(names));
  for k = 1:numel(names)
    children{k} = action(names{k}, 'colormap', names{k});
  end
  node = struct('text', 'Standard Colormaps', 'children', {children});
end
%=============================================================================
function choices = markers()
  choices = {'+', '+'; 'o', 'o'; '*', '*'; '.', '.'; 'x', 'x'; 'square', 'square'; ...
    'diamond', 'diamond'; 'v', 'v'; '^', '^'; '>', '>'; '<', '<'; ...
    'pentagram', 'pentagram'; 'hexagram', 'hexagram'; 'none', 'none'};
end
%=============================================================================
function choices = legendLocations()
  names = {'north', 'south', 'east', 'west', 'northeast', 'northwest', 'southeast', ...
    'southwest', 'northoutside', 'southoutside', 'eastoutside', 'westoutside', ...
    'northeastoutside', 'northwestoutside', 'southeastoutside', 'southwestoutside', ...
    'best', 'bestoutside'};
  choices = [cellfun(@locationLabel, names, 'UniformOutput', false)', names'];
end
%=============================================================================
function choices = colorbarLocations()
  names = {'north', 'south', 'east', 'west', 'northoutside', 'southoutside', ...
    'eastoutside', 'westoutside'};
  choices = [cellfun(@locationLabel, names, 'UniformOutput', false)', names'];
end
%=============================================================================
function label = locationLabel(name)
  % "northeastoutside" reads "Northeast Outside"
  label = [upper(name(1)), name(2:end)];
  label = strrep(label, 'outside', ' Outside');
end
%=============================================================================
function [items, ops] = flatten(nodes, ops)
  % menus for the page: each entry with an op gets the handle of its index in ops
  items = cell(1, numel(nodes));
  for k = 1:numel(nodes)
    node = nodes{k};
    item = struct('handle', 0, 'text', node.text);
    if isfield(node, 'separator')
      item.separator = true;
    end
    if isfield(node, 'checked')
      item.checked = true;
    end
    if isfield(node, 'children')
      [children, ops] = flatten(node.children, ops);
      item.handle = -numel(ops) - k;
      item.children = children;
    else
      ops{end + 1} = node.op;
      item.handle = numel(ops);
    end
    items{k} = item;
  end
end
%=============================================================================
function record = applyOp(f, op)
  record = [];
  targets = findall(f, 'Selected', 'on');
  if isempty(targets)
    targets = f;
  end
  switch op.kind
    case 'set'
      record = setProperties(f, targets, op.values);
    case 'colormap'
      bars = targets(arrayfun(@(t) isgraphics(t, 'colorbar'), targets));
      record = setProperties(f, bars, struct('Colormap', feval(op.value, 256)));
    case 'legend'
      record = toggleLegends(f, targets);
    case 'clear'
      axesTargets = targets(arrayfun(@(t) isgraphics(t, 'axes'), targets));
      children = gobjects(0);
      for k = 1:numel(axesTargets)
        children = [children; get(axesTargets(k), 'Children')]; %#ok<AGROW>
      end
      if ~isempty(children)
        record = web_figure_objects('remove', f, children, 'delete');
      end
    case 'inspect'
      inspect(targets(end));
    otherwise
      error('Nelson:graphics:unknownEditAction', 'Unknown plot edit action.');
  end
end
%=============================================================================
function record = setProperties(f, targets, values)
  % the history record of the properties given: before and after, each object
  % that has them
  names = fieldnames(values);
  before = cell(1, numel(targets));
  after = cell(1, numel(targets));
  for k = 1:numel(targets)
    if all(cellfun(@(name) isprop(targets(k), name), names))
      [before{k}, after{k}] = setValues(targets(k), names, values);
    end
  end
  changed = ~cellfun(@isempty, before);
  record = [];
  if any(changed)
    record = struct('kind', 'props', 'item', 'props', 'parent', ...
      nelson.graphics.internal.webGraphicsHandle(f, 'number'), 'handle', -1, 'before', {before(changed)}, ...
      'after', {after(changed)}, 'props', struct());
  end
end
%=============================================================================
function [old, new] = setValues(target, names, values)
  % the values of one object before and after, both empty when none changed
  old = struct('handle', nelson.graphics.internal.webGraphicsHandle(target, 'number'));
  new = old;
  for n = 1:numel(names)
    old.(names{n}) = get(target, names{n});
  end
  for n = 1:numel(names)
    set(target, names{n}, menuValue(names{n}, values.(names{n})));
    new.(names{n}) = get(target, names{n});
  end
  if isequal(old, new)
    old = [];
    new = [];
  end
end
%=============================================================================
function value = menuValue(name, value)
  % a color comes as a column, a text of several lines with line breaks
  if isnumeric(value) && isvector(value)
    value = value(:)';
  elseif strcmp(name, 'String') && ischar(value) && any(value == newline)
    value = strsplit(value, newline)';
  end
end
%=============================================================================
function record = toggleLegends(f, targets)
  % a legend shown is an object added, a legend hidden one taken away
  axesTargets = targets(arrayfun(@(t) isgraphics(t, 'axes'), targets));
  record = [];
  if isempty(axesTargets)
    return;
  end
  ax = axesTargets(end);
  lg = get(ax, 'Legend');
  if ~isempty(lg) && isgraphics(lg)
    record = web_figure_objects('remove', f, lg, 'delete');
  else
    lg = legend(ax, 'show');
    record = web_figure_objects('added', f, lg, 'paste');
  end
end
%=============================================================================
