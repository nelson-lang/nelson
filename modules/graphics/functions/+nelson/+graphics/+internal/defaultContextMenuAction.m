%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function defaultContextMenuAction(source, event, target)
  % The items of the default menus of legend, colorbar and data tip run here; the
  % Tag of the item chosen names the action. defaultContextMenuAction(menu, 'open',
  % object) records the object a menu opens on and updates its check marks.
  persistent openedOn
  if isempty(openedOn)
    openedOn = dictionary();
  end
  if nargin == 3 && ischar(event) && strcmp(event, 'open')
    openedOn(menuKey(source)) = {target};
    refreshChecks(source, target);
    return
  end
  menu = contextMenuOf(source);
  target = [];
  if ~isempty(menu) && numEntries(openedOn) > 0 && isKey(openedOn, menuKey(menu))
    target = openedOn(menuKey(menu));
    target = target{1};
  end
  parts = strsplit(source.Tag, ':');
  if strcmp(parts{1}, 'scribe')
    if isempty(target) || ~isgraphics(target)
      target = ownerOf(menu, parts{2});
    end
    if isempty(target) || ~isgraphics(target)
      return
    end
    if strcmp(parts{2}, 'legend')
      legendAction(target, parts(3:end));
    else
      colorbarAction(target, parts(3:end));
    end
  else
    datatipAction(source.Tag, target, ancestor(menu, 'figure'));
  end
end
%=============================================================================
function legendAction(lg, parts)
  value = '';
  if numel(parts) > 1
    value = parts{2};
  end
  switch parts{1}
    case 'delete'
      delete(lg);
    case {'edittitle', 'color', 'edgecolor', 'font'}
      legendDialog(lg, parts{1});
    case 'linewidth'
      lg.LineWidth = str2double(value);
    case {'interpreter', 'location', 'orientation'}
      set(lg, parts{1}, value);
    case 'numcolumns'
      if strcmp(value, 'auto')
        lg.NumColumnsMode = 'auto';
      else
        lg.NumColumns = str2double(value);
      end
    case 'propedit'
      inspect(lg);
  end
end
%=============================================================================
function legendDialog(lg, name)
  % the items that ask the user before changing the legend
  switch name
    case 'edittitle'
      answer = inputdlg({'Title'}, 'Edit Title', 1, {char(lg.Title.String)});
      if ~isempty(answer)
        lg.Title.String = answer{1};
      end
    case 'font'
      chosen = uisetfont(struct('FontName', lg.FontName, 'FontSize', lg.FontSize, ...
        'FontWeight', char(lg.FontWeight), 'FontAngle', char(lg.FontAngle)));
      if isstruct(chosen)
        set(lg, 'FontName', chosen.FontName, 'FontSize', chosen.FontSize, ...
          'FontWeight', chosen.FontWeight, 'FontAngle', chosen.FontAngle);
      end
    otherwise
      property = 'Color';
      if strcmp(name, 'edgecolor')
        property = 'EdgeColor';
      end
      chosen = uisetcolor(get(lg, property));
      if isnumeric(chosen) && numel(chosen) == 3
        set(lg, property, chosen);
      end
  end
end
%=============================================================================
function colorbarAction(cb, parts)
  switch parts{1}
    case 'delete'
      delete(cb);
    case 'location'
      cb.Location = parts{2};
    case 'colormap'
      colormap(colorbarAxes(cb), feval(parts{2}));
    case 'propedit'
      inspect(cb);
  end
end
%=============================================================================
function datatipAction(tag, tip, fig)
  if isempty(fig) || ~isgraphics(fig)
    return
  end
  cursor = datacursormode(fig);
  switch tag
    case {'EditProperties', 'DataCursorDeleteDatatip'}
      if isgraphics(tip) && strcmp(tag, 'EditProperties')
        inspect(tip);
      elseif isgraphics(tip)
        delete(tip);
      end
    case {'DataCursorMousePosition', 'DataCursorSnapDataVertex'}
      cursor.SnapToDataVertex = onOffText(strcmp(tag, 'DataCursorSnapDataVertex'));
    case 'DataCursorDeleteAll'
      cursor.removeAllDataCursors();
    case {'DataCursorExport', 'DataCursorSelectText'}
      datatipDialog(tag, cursor);
    case 'DataCursorDeleteText'
      cursor.UpdateFcn = [];
  end
end
%=============================================================================
function datatipDialog(tag, cursor)
  % the items that ask the user: a variable name, or the file of an update function
  if strcmp(tag, 'DataCursorExport')
    answer = inputdlg({'Enter the variable name'}, 'Export Cursor Data to Workspace', 1, ...
      {cursor.DefaultExportVarName});
    if ~isempty(answer) && isvarname(answer{1})
      assignin('base', answer{1}, cursor.getCursorInfo());
    end
  else
    [file, ~] = uigetfile('*.m', 'Choose from File');
    if ischar(file)
      [~, name] = fileparts(file);
      cursor.UpdateFcn = str2func(name);
    end
  end
end
%=============================================================================
function refreshChecks(menu, target)
  % the check marks follow the values of the object the menu opens on
  if ~isgraphics(target)
    return
  end
  items = findall(menu, 'Type', 'uimenu');
  for k = 1:numel(items)
    checked = itemChecked(items(k).Tag, target);
    if ~isempty(checked)
      items(k).Checked = onOffText(checked);
    elseif strcmp(items(k).Tag, 'scribe:legend:numcolumns')
      items(k).Enable = 'on';
    end
  end
end
%=============================================================================
function checked = itemChecked(tag, target)
  checked = [];
  parts = strsplit(tag, ':');
  if numel(parts) == 4 && strcmp(parts{1}, 'scribe')
    checked = isCurrent(target, parts{2}, parts{3}, parts{4});
  elseif any(strcmp(tag, {'DataCursorSnapDataVertex', 'DataCursorMousePosition'}))
    snap = strcmp(char(datacursormode(ancestor(target, 'figure')).SnapToDataVertex), 'on');
    checked = snap == strcmp(tag, 'DataCursorSnapDataVertex');
  end
end
%=============================================================================
function tf = isCurrent(target, kind, name, value)
  tf = [];
  if ~strcmp(target.Type, kind)
    return
  end
  switch name
    case {'interpreter', 'location', 'orientation'}
      tf = strcmpi(char(get(target, name)), value);
    case 'linewidth'
      tf = abs(target.LineWidth - str2double(value)) < 1e-9;
    case 'numcolumns'
      if strcmp(value, 'auto')
        tf = strcmp(char(target.NumColumnsMode), 'auto');
      else
        tf = strcmp(char(target.NumColumnsMode), 'manual') && target.NumColumns == str2double(value);
      end
    case 'colormap'
      map = colormap(colorbarAxes(target));
      tf = isequal(map, feval(value, size(map, 1)));
  end
end
%=============================================================================
function ax = colorbarAxes(cb)
  ax = [];
  if isprop(cb, 'Axes')
    ax = cb.Axes;
  end
  if isempty(ax) || ~isgraphics(ax)
    ax = ancestor(cb, 'figure');
  end
end
%=============================================================================
function value = onOffText(tf)
  value = 'off';
  if tf
    value = 'on';
  end
end
%=============================================================================
function menu = contextMenuOf(item)
  menu = item;
  while ~isempty(menu) && isgraphics(menu) && ~isgraphics(menu, 'uicontextmenu')
    menu = menu.Parent;
  end
  if ~isempty(menu) && ~isgraphics(menu, 'uicontextmenu')
    menu = [];
  end
end
%=============================================================================
function target = ownerOf(menu, kind)
  % a menu chosen without being opened on an object: the object that holds it
  target = [];
  candidates = findall(groot, 'Type', kind);
  for k = 1:numel(candidates)
    if isequal(candidates(k).ContextMenu, menu)
      target = candidates(k);
      return
    end
  end
end
%=============================================================================
function key = menuKey(menu)
  key = nelson.graphics.internal.webGraphicsHandle(menu, 'number');
end
%=============================================================================
