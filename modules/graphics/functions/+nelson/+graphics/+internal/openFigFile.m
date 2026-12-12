%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function fig = openFigFile(filename, visibleAction)
  % Rebuilds the figure saved in a MAT-file figure file: figure, axes, line, surface,
  % patch, text, image and bar objects, and legends, with the properties saved as set.
  figfile = nelson.graphics.internal.readFigFile(filename);
  fig = figure('Visible', 'off');
  objects = figfile.objects;
  saved = objects(figfile.root);
  applySaved(fig, saved, {'Position', 'OuterPosition', 'InnerPosition', 'Visible', ...
    'Units', 'DefaultTools', 'PointerShapeCData', 'PointerShapeHotSpot', 'CloseRequestFcn'});
  setFigurePosition(fig, saved, objects);
  handles = cell(1, numel(objects));
  children = childRefs(saved);
  for k = numel(children):-1:1
    handles = createObject(fig, children(k), objects, handles);
  end
  for k = numel(children):-1:1
    if strcmp(kindOf(objects(children(k))), 'Legend')
      createLegend(objects(children(k)), handles);
    end
  end
  set(fig, 'FileName', filename);
  set(fig, 'Visible', figureVisibility(saved, visibleAction));
end
%=============================================================================
function handles = createObject(parent, index, objects, handles)
  % objects are told apart by the last part of their class name
  saved = objects(index);
  h = [];
  switch kindOf(saved)
    case 'Axes'
      [h, handles] = createAxes(parent, saved, objects, handles);
    case 'Line'
      h = line('Parent', parent, 'XData', savedValue(saved, 'XData_I'), ...
        'YData', savedValue(saved, 'YData_I'), 'ZData', savedValue(saved, 'ZData_I'));
      applySaved(h, saved, {'XData', 'YData', 'ZData'});
      restoreAutoMode(h, saved, 'XData');
    case 'Surface'
      h = surface('Parent', parent, 'ZData', savedValue(saved, 'ZData_I'));
      applySaved(h, saved, {'ZData'});
    case 'Patch'
      h = createPatch(parent, saved);
    case 'Text'
      h = text('Parent', parent, 'String', '');
      applySaved(h, saved, {});
    case 'Image'
      h = image('Parent', parent, 'CData', savedValue(saved, 'CData_I'));
      applySaved(h, saved, {'CData'});
    case 'Bar'
      h = bar(parent, savedValue(saved, 'XData_I'), savedValue(saved, 'YData_I'));
      applySaved(h, saved, {'XData', 'YData', 'CData'});
  end
  handles{index} = h;
end
%=============================================================================
function kind = kindOf(saved)
  dots = find(saved.class == '.', 1, 'last');
  kind = saved.class(dots + 1:end);
end
%=============================================================================
function refs = childRefs(saved)
  % the children are saved under a name ending with '.SerializableChildren'
  refs = [];
  index = find(endsWith(saved.names, '.SerializableChildren'), 1);
  if ~isempty(index) && isstruct(saved.values{index}) && isfield(saved.values{index}, 'refs')
    refs = saved.values{index}.refs;
  end
end
%=============================================================================
function [ax, handles] = createAxes(parent, saved, objects, handles)
  ax = axes('Parent', parent);
  skipped = {'Position', 'InnerPosition', 'OuterPosition', 'ActivePositionProperty', 'LooseInset', ...
    'Colormap', 'XLim', 'YLim', 'ZLim', 'CLim', 'NextPlot'};
  % the camera and the aspect ratios are saved even when computed from the view
  computed = {'CameraPosition', 'CameraTarget', 'CameraUpVector', 'CameraViewAngle', ...
    'DataAspectRatio', 'PlotBoxAspectRatio'};
  for k = 1:numel(computed)
    if ~strcmp(savedValue(saved, [computed{k}, 'Mode']), 'manual')
      skipped{end + 1} = computed{k}; %#ok<AGROW>
    end
  end
  applySaved(ax, saved, skipped);
  applyAxesLayout(ax, saved);
  % the children are added to the axes as they are, then the saved state is applied
  set(ax, 'NextPlot', 'add');
  children = childRefs(saved);
  for k = numel(children):-1:1
    handles = createObject(ax, children(k), objects, handles);
  end
  nextPlot = savedValue(saved, 'NextPlot_I');
  if ~ischar(nextPlot) || isempty(nextPlot)
    nextPlot = 'replace';
  end
  set(ax, 'NextPlot', nextPlot);
  space = objectAt(objects, savedRefs(saved, 'DataSpace_I'));
  applyLimits(ax, space, {'XLim', 'YLim', 'ZLim'});
  applyNamed(ax, space, {'XDir', 'YDir', 'ZDir', 'XScale', 'YScale', 'ZScale'});
  applyLimits(ax, objectAt(objects, savedRefs(saved, 'ColorSpace_I')), {'CLim'});
  applyAxesTexts(ax, saved, objects);
end
%=============================================================================
function applyAxesLayout(ax, saved)
  if strcmp(savedValue(saved, 'PositionConstraint_I'), 'outerposition')
    positionName = 'OuterPosition';
  else
    positionName = 'Position';
  end
  position = savedValue(saved, [positionName, '_I']);
  if isnumeric(position) && numel(position) == 4
    set(ax, positionName, position);
  end
  colors = savedValue(saved, 'Colormap_I');
  if isnumeric(colors) && size(colors, 2) == 3
    colormap(ax, colors);
  end
end
%=============================================================================
function applyAxesTexts(ax, saved, objects)
  applyText(ax.Title, objectAt(objects, savedRefs(saved, 'Title_IS')));
  applyText(ax.Subtitle, objectAt(objects, savedRefs(saved, 'Subtitle_IS')));
  labels = {'XLabel', 'YLabel', 'ZLabel'};
  rulers = {'XRuler_I', 'YRuler_I', 'ZRuler_I'};
  for k = 1:3
    ruler = objectAt(objects, savedRefs(saved, rulers{k}));
    if ~isempty(ruler)
      applyText(ax.(labels{k}), objectAt(objects, savedRefs(ruler, 'Label_IS')));
    end
  end
end
%=============================================================================
function createLegend(saved, handles)
  ax = handleAt(handles, savedRefs(saved, 'Axes_I'));
  if isempty(ax)
    return
  end
  plotted = savedRefs(saved, 'PlotChildren_I');
  items = [];
  for k = 1:numel(plotted)
    item = handleAt(handles, plotted(k));
    if ~isempty(item)
      items = [items, item]; %#ok<AGROW>
    end
  end
  labels = savedValue(saved, 'SerializableString_I');
  if isempty(items) || ~iscell(labels) || numel(labels) ~= numel(items)
    return
  end
  lgd = legend(ax, items, labels);
  applySaved(lgd, saved, {'Axes', 'PlotChildren', 'PlotChildrenExcluded', 'PlotChildrenSpecified', ...
    'String', 'SerializableString', 'Height', 'Width', 'Position', 'ButtonDownFcn', 'Tag'});
end
%=============================================================================
function restoreAutoMode(h, saved, name)
  % data saved without its mode was computed: its mode goes back to 'auto'
  if isempty(savedValue(saved, [name, 'Mode'])) && isprop(h, [name, 'Mode'])
    set(h, [name, 'Mode'], 'auto');
  end
end
%=============================================================================
function h = handleAt(handles, refs)
  h = [];
  if ~isempty(refs) && refs(1) <= numel(handles)
    h = handles{refs(1)};
  end
end
%=============================================================================
function h = createPatch(parent, saved)
  vertices = savedValue(saved, 'Vertices_I');
  faces = savedValue(saved, 'Faces_I');
  if isempty(faces)
    faces = 1:size(vertices, 1);
  end
  if size(vertices, 2) >= 2 && size(faces, 1) == 1
    % one face given by its corners: the patch keeps them as XData, YData (and ZData)
    corners = vertices(faces, :);
    if size(vertices, 2) == 2
      h = patch('Parent', parent, 'XData', corners(:, 1), 'YData', corners(:, 2));
    else
      h = patch('Parent', parent, 'XData', corners(:, 1), 'YData', corners(:, 2), 'ZData', corners(:, 3));
    end
  else
    h = patch('Parent', parent, 'Vertices', vertices, 'Faces', faces);
  end
  applySaved(h, saved, {'Vertices', 'Faces'});
end
%=============================================================================
function applyText(h, saved)
  if ~isempty(saved)
    applySaved(h, saved, {'Description', 'HandleVisibility', 'Layer'});
  end
end
%=============================================================================
function applyLimits(ax, space, names)
  if isempty(space)
    return
  end
  % limits set by hand are saved with their infinite bounds, under a manual mode
  for k = 1:numel(names)
    limits = savedValue(space, [names{k}, 'WithInfs_I']);
    if strcmp(savedValue(space, [names{k}, 'WithInfsMode']), 'manual') && isnumeric(limits)
      set(ax, names{k}, limits);
    end
  end
end
%=============================================================================
function applySaved(h, saved, skipped)
  % A saved value X_I (or X_IS) is applied when XMode is 'manual' or the object has no
  % XMode; without a saved mode, only data and colors taken from the color order are
  % kept (data go back to their 'auto' mode). Units come first, so positions follow them.
  dataNames = {'XData', 'YData', 'ZData', 'CData'};
  colorNames = {'Color', 'FaceColor', 'EdgeColor', 'MarkerFaceColor', 'MarkerEdgeColor'};
  [publicNames, values] = savedProperties(saved);
  order = [find(contains(publicNames, 'Units')), find(~contains(publicNames, 'Units'))];
  for k = order
    name = publicNames{k};
    value = values{k};
    if any(strcmp(name, skipped)) || ~isprop(h, name) || (isstruct(value) && isfield(value, 'refs'))
      continue
    end
    computedValue = ~strcmp(savedValue(saved, [name, 'Mode']), 'manual') && isprop(h, [name, 'Mode']);
    if ~computedValue || any(strcmp(name, [dataNames, colorNames]))
      setSaved(h, name, value, computedValue && any(strcmp(name, dataNames)));
    end
  end
  applyManualDefaults(h, saved, publicNames, skipped);
end
%=============================================================================
function setSaved(h, name, value, backToAuto)
  try
    set(h, name, value);
    if backToAuto
      set(h, [name, 'Mode'], 'auto');
    end
  catch
    % a value this object does not take is left at its default
  end
end
%=============================================================================
function applyManualDefaults(h, saved, publicNames, skipped)
  % A value equal to its class default is not saved, only its 'manual' mode.
  defaults = struct('DataAspectRatio', [1 1 1], 'PlotBoxAspectRatio', [1 1 1], ...
    'CameraUpVector', [0 0 1]);
  manualModes = saved.names(endsWith(saved.names, 'Mode') & strcmp(saved.values, 'manual'));
  for k = 1:numel(manualModes)
    modeName = manualModes{k};
    name = modeName(1:end - 4);
    if isempty(name) || any(strcmp(name, [publicNames, skipped])) || ~isvarname(name) ...
        || ~isprop(h, name) || ~isprop(h, modeName)
      continue
    end
    if isfield(defaults, name)
      setSaved(h, name, defaults.(name), false);
    else
      setSaved(h, modeName, 'manual', false);
    end
  end
end
%=============================================================================
function applyNamed(h, saved, names)
  if isempty(saved)
    return
  end
  for k = 1:numel(names)
    value = savedValue(saved, [names{k}, '_I']);
    if ischar(value) && ~isempty(value)
      set(h, names{k}, value);
    end
  end
end
%=============================================================================
function [publicNames, values] = savedProperties(saved)
  publicNames = {};
  values = {};
  for k = 1:numel(saved.names)
    name = saved.names{k};
    if endsWith(name, '_IS')
      publicName = name(1:end - 3);
    elseif endsWith(name, '_I')
      publicName = name(1:end - 2);
    else
      continue
    end
    if isvarname(publicName)
      publicNames{end + 1} = publicName; %#ok<AGROW>
      values{end + 1} = saved.values{k}; %#ok<AGROW>
    end
  end
end
%=============================================================================
function setFigurePosition(fig, saved, objects)
  storage = objectAt(objects, savedRefs(saved, 'StoragePosition'));
  if isempty(storage)
    return
  end
  units = savedValue(storage, 'Units_I');
  position = savedValue(storage, 'PositionCache');
  if ischar(units) && ~isempty(units)
    set(fig, 'Units', units);
  end
  if isnumeric(position) && numel(position) == 4
    set(fig, 'Position', position);
  end
end
%=============================================================================
function visible = figureVisibility(saved, visibleAction)
  switch visibleAction
    case 'visible'
      visible = 'on';
    case 'invisible'
      visible = 'off';
    otherwise
      visible = savedValue(saved, 'Visible_I');
      if ~ischar(visible) || isempty(visible)
        visible = 'on';
      end
  end
end
%=============================================================================
function value = savedValue(saved, name)
  value = [];
  k = find(strcmp(saved.names, name), 1);
  if ~isempty(k)
    value = saved.values{k};
  end
end
%=============================================================================
function refs = savedRefs(saved, name)
  refs = [];
  value = savedValue(saved, name);
  if isstruct(value) && isfield(value, 'refs')
    refs = value.refs;
  end
end
%=============================================================================
function object = objectAt(objects, refs)
  object = [];
  if ~isempty(refs)
    object = objects(refs(1));
  end
end
%=============================================================================
