%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% The property model of the inspector: one entry per visible property, its kind,
% the text it shows and the value an editor starts from.
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = plot(ax, 1:10, 'DisplayName', 'courbe');
h.LineWidth = 2.5;
h.Color = [0 0.5 1];
model = nelson.graphics.internal.inspectorModel(h);
asserts.isequal(model.handle, nelson.graphics.internal.webGraphicsHandle(h, 'number'));
asserts.isequal(model.type, 'line');
asserts.isequal(model.label, 'courbe');
names = cellfun(@(entry) entry.name, model.properties, 'UniformOutput', false);
asserts.isequal(names(:), properties(h));
entry = local_entry(model, 'LineWidth');
asserts.isequal(entry.kind, 'number');
asserts.isequal(entry.value, 2.5);
asserts.isequal(entry.display, '2.5000');
asserts.istrue(entry.writable);
entry = local_entry(model, 'Color');
asserts.isequal(entry.kind, 'color');
asserts.isequal(entry.value, h.Color);
asserts.isequal(entry.display, '[0 0.5000 1]');
entry = local_entry(model, 'LineStyle');
asserts.isequal(entry.kind, 'enum');
asserts.isequal(entry.display, '-');
asserts.istrue(any(strcmp(entry.choices, '--')));
% an on/off property reads as its text, among its two choices
entry = local_entry(model, 'Visible');
asserts.isequal(entry.kind, 'enum');
asserts.isequal(entry.value, 'on');
asserts.isequal(entry.display, 'on');
% large data is summarised, never shipped
entry = local_entry(model, 'YData');
asserts.isequal(entry.kind, 'info');
asserts.isequal(entry.display, ['1', char(215), '10 double']);
asserts.istrue(isempty(entry.value));
entry = local_entry(model, 'Type');
asserts.isfalse(entry.writable);
asserts.isequal(entry.kind, 'text');
% an object value is summarised by its own size: an empty table shows []
entry = local_entry(model, 'SourceTable');
asserts.isequal(entry.display, '[]');
%=============================================================================
model = nelson.graphics.internal.inspectorModel(ax);
asserts.isequal(model.type, 'axes');
asserts.isequal(model.label, 'axes');
entry = local_entry(model, 'XLim');
asserts.isequal(entry.kind, 'vector');
asserts.isequal(entry.value, ax.XLim);
asserts.isequal(entry.display, '[1 10]');
entry = local_entry(model, 'Children');
asserts.isequal(entry.kind, 'info');
% the label falls back to the Tag when there is no DisplayName
ax.Tag = 'principal';
model = nelson.graphics.internal.inspectorModel(ax);
asserts.isequal(model.label, 'principal');
%=============================================================================
model = nelson.graphics.internal.inspectorModel(groot);
asserts.isequal(model.type, 'root');
asserts.isequal(numel(model.properties), numel(properties(groot)));
%=============================================================================
% an edit from the inspector brings back the model of the edited object
fh = nelson.graphics.internal.webGraphicsHandle(f, 'number');
lh = nelson.graphics.internal.webGraphicsHandle(h, 'number');
request = struct('action', 'properties', 'objectHandle', lh, ...
  'properties', struct('LineWidth', 4), 'inspect', true);
reply = jsondecode(nelson.graphics.internal.webFigureAction(fh, jsonencode(request)));
asserts.isequal(h.LineWidth, 4);
asserts.isequal(reply.model.handle, lh);
asserts.istrue(isfield(reply, 'tree'));
entry = local_entry(reply.model, 'LineWidth');
asserts.isequal(entry.value, 4);
% without the flag, the answer stays as before
request = rmfield(request, 'inspect');
reply = jsondecode(nelson.graphics.internal.webFigureAction(fh, jsonencode(request)));
asserts.isfalse(isfield(reply, 'model'));
%=============================================================================
asserts.checkerror('nelson.graphics.internal.inspectorModel(3);', ...
  getString(message('Nelson:graphics:expectedScalarGraphicsObject')));
close(f);
%=============================================================================
function entry = local_entry(model, name)
  properties = model.properties;
  if isstruct(properties)
    properties = num2cell(properties);
  end
  entry = [];
  for k = 1:numel(properties)
    if strcmp(properties{k}.name, name)
      entry = properties{k};
      return
    end
  end
  error('no %s entry', name);
end
%=============================================================================
