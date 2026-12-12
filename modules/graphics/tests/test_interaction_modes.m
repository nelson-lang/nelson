%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% One exploration mode per figure: turning one on ends the others, turning
% one off leaves the figure without mode.
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
state = @() {char(get(zoom(f), 'Enable')), char(get(pan(f), 'Enable')), ...
  char(get(rotate3d(f), 'Enable')), char(get(datacursormode(f), 'Enable')), ...
  char(get(brush(f), 'Enable'))};
assert_isequal(state(), {'off', 'off', 'off', 'off', 'off'});
zoom(f, 'on');
assert_isequal(state(), {'on', 'off', 'off', 'off', 'off'});
pan(f, 'on');
assert_isequal(state(), {'off', 'on', 'off', 'off', 'off'});
pan(f, 'off');
assert_isequal(state(), {'off', 'off', 'off', 'off', 'off'});
rotate3d(f, 'on');
assert_isequal(state(), {'off', 'off', 'on', 'off', 'off'});
datacursormode(f, 'on');
assert_isequal(state(), {'off', 'off', 'off', 'on', 'off'});
brush(f, 'on');
assert_isequal(state(), {'off', 'off', 'off', 'off', 'on'});
% turning off a mode that is not on keeps the current one
zoom(f, 'on');
datacursormode(f, 'off');
assert_isequal(state(), {'on', 'off', 'off', 'off', 'off'});
zoom(f, 'off');
%=============================================================================
% a figure or an axes on its own toggles the mode
rotate3d(f);
assert_isequal(char(get(rotate3d(f), 'Enable')), 'on');
rotate3d(f);
assert_isequal(char(get(rotate3d(f), 'Enable')), 'off');
pan(f);
assert_isequal(char(get(pan(f), 'Enable')), 'on');
pan(ax);
assert_isequal(char(get(pan(f), 'Enable')), 'off');
zoom(ax);
assert_isequal(char(get(zoom(f), 'Enable')), 'on');
zoom(f, 'toggle');
assert_isequal(char(get(zoom(f), 'Enable')), 'off');
% asking for the mode object keeps the mode as it is
p = pan(f);
assert_isequal(char(p.Enable), 'off');
%=============================================================================
% xon and yon turn the mode on along one direction, which lasts after off
zoom(f, 'xon');
z = zoom(f);
assert_isequal(char(z.Enable), 'on');
assert_isequal(z.Motion, 'horizontal');
zoom(f, 'off');
assert_isequal(z.Motion, 'horizontal');
pan(f, 'yon');
assert_isequal(char(p.Enable), 'on');
assert_isequal(p.Motion, 'vertical');
pan(f, 'on');
assert_isequal(p.Motion, 'vertical');
z.Motion = 'both';
p.Motion = 'both';
pan(f, 'off');
%=============================================================================
% inmode and outmode choose the direction of the zoom mode
zoom(f, 'outmode');
assert_isequal(char(z.Enable), 'on');
assert_isequal(z.Direction, 'out');
zoom(f, 'inmode');
assert_isequal(z.Direction, 'in');
zoom(f, 'off');
%=============================================================================
% the mode objects: one per figure, Enable sets the mode
r = rotate3d(f);
assert_isequal(class(z), 'ZoomObject');
assert_isequal(class(p), 'PanObject');
assert_isequal(class(r), 'RotateObject');
assert_istrue(z == zoom(f));
assert_isequal(z.FigureHandle, f);
assert_isequal(p.FigureHandle, f);
assert_isequal(r.FigureHandle, f);
assert_isequal(r.RotateStyle, 'orbit');
assert_isequal(z.RightClickAction, 'PostContextMenu');
assert_isequal(char(z.UseLegacyExplorationModes), 'off');
for name = {'ButtonDownFilter', 'ActionPreCallback', 'ActionPostCallback', 'ContextMenu'}
  assert_istrue(isprop(z, name{1}) && isprop(p, name{1}) && isprop(r, name{1}));
end
p.Enable = 'on';
assert_isequal(state(), {'off', 'on', 'off', 'off', 'off'});
r.Enable = true;
assert_isequal(state(), {'off', 'off', 'on', 'off', 'off'});
r.Enable = 'off';
assert_isequal(state(), {'off', 'off', 'off', 'off', 'off'});
r.RotateStyle = 'box';
assert_isequal(r.RotateStyle, 'box');
% the window turns the outline of the plot box only, in its aspect
surf(ax, peaks(10));
pbaspect(ax, [2 1 1]);
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(list.interactionMode.rotateStyle, 'box');
assert_isequal(list.rotatableAxes.boxAspect, [2; 1; 1]);
r.RotateStyle = 'orbit';
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(list.interactionMode, 'rotateStyle'));
%=============================================================================
% invalid options and values
assert_checkerror('pan(f, ''bogus'')', sprintf('%s
%s', _('Invalid input argument at position 2.'), ...
  _('Value must be member of the compared value.')));
assert_checkerror('z.Motion = ''diagonal'';', _('Motion must be ''horizontal'', ''vertical'' or ''both''.'));
assert_checkerror('z.Direction = ''sideways'';', _('Direction must be ''in'' or ''out''.'));
assert_checkerror('r.RotateStyle = ''spin'';', _('RotateStyle must be ''orbit'' or ''box''.'));
assert_checkerror('p.Enable = ''maybe'';', _('Enable must be ''on'' or ''off''.'));
assert_checkerror('pan(line(ax), ''on'')', _('A figure or axes handle is expected.'));
close(f);
%=============================================================================
% the page follows the mode: the display list carries it with a revision that
% grows at each change, and a tool picked on the page becomes the mode
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
fh = nelson.graphics.internal.webGraphicsHandle(f, 'number');
modeOf = @() getfield(jsondecode(nelson.graphics.internal.webDisplayList(f)), 'interactionMode');
before = modeOf();
assert_isequal(before.mode, 'none');
pan(f, 'on');
after = modeOf();
assert_isequal(after.mode, 'pan');
assert_istrue(after.revision > before.revision);
nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'mode', 'mode', 'zoom')));
assert_isequal(char(get(zoom(f), 'Enable')), 'on');
nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'mode', 'mode', 'inspect')));
assert_isequal(modeOf().mode, 'none');
% the inspection tool keeps data cursor mode, whose clicks it shares
datacursormode(f, 'on');
nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'mode', 'mode', 'inspect')));
assert_isequal(char(get(datacursormode(f), 'Enable')), 'on');
assert_checkerror(['nelson.graphics.internal.webFigureAction(', ...
  'fh, jsonencode(struct(''action'', ''mode'', ''mode'', ''lasso'')));'], ...
  _('Unknown figure tool.'));
close(f);
%=============================================================================
% Motion of the zoom and pan modes keeps their gestures to one direction
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
set(ax, 'XLim', [0 10], 'YLim', [0 10]);
fh = nelson.graphics.internal.webGraphicsHandle(f, 'number');
ah = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
zoom(f, 'xon');
nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'zoom', 'axesHandle', ah, 'factor', 2)));
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
assert_isequal(ax.YLim, [0 10]);
pan(f, 'yon');
nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'pan', 'axesHandle', ah, 'dxFrac', 0.1, ...
  'dyFrac', 0.1)));
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
assert_isapprox(ax.YLim, [1 11], 1e-12);
% outside the mode, a gesture moves both directions
pan(f, 'off');
nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'pan', 'axesHandle', ah, 'dxFrac', 0.1, ...
  'dyFrac', 0)));
assert_isapprox(ax.XLim, [2 7], 1e-12);
close(f);
%=============================================================================
