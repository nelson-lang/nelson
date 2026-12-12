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
f = figure('Visible', 'off', 'Tag', 'fig1');
p = uipanel(f, 'Tag', 'panel1');
b = uicontrol(p, 'Style', 'pushbutton', 'Tag', 'btn');
e1 = uicontrol(f, 'Style', 'edit', 'Tag', 'dup');
e2 = uicontrol(f, 'Style', 'edit', 'Tag', 'dup');
e3 = uicontrol(f, 'Style', 'edit', 'Tag', 'dup');
ax = axes(f);
ln = plot(ax, 1:3, 'Tag', 'myline');
u = uicontrol(f, 'Style', 'text');
m = uimenu(f, 'Tag', 'menu1', 'Text', 'M');
uicontrol(f, 'Tag', 'bad tag');
uicontrol(f, 'Tag', '1abc');
h = guihandles(b);
fields = fieldnames(h);
for name = {'fig1', 'panel1', 'btn', 'dup', 'myline', 'menu1'}
  assert_istrue(any(strcmp(fields, name{1})));
end
assert_isfalse(any(strcmp(fields, 'bad tag')));
assert_isfalse(any(strcmp(fields, '1abc')));
assert_istrue(h.fig1 == f);
assert_istrue(h.btn == b);
assert_istrue(h.myline == ln);
% a repeated tag gives every object, newest first
assert_isequal(size(h.dup), [1 3]);
assert_istrue(h.dup(1) == e3);
assert_istrue(h.dup(3) == e1);
%=============================================================================
% hidden objects count too
uicontrol(f, 'Tag', 'hv', 'HandleVisibility', 'off');
h = guihandles(f);
assert_istrue(isfield(h, 'hv'));
figure(f);
h2 = guihandles();
assert_isequal(sort(fieldnames(h2)), sort(fieldnames(h)));
f2 = figure('Visible', 'off');
h3 = guihandles(f2);
assert_istrue(isstruct(h3));
assert_isequal(size(h3), [1 1]);
%=============================================================================
msg = _('Object must be a figure or one of its descendants.');
assert_checkerror('guihandles(''x'')', msg, 'Nelson:guihandles:invalidInput');
assert_checkerror('guihandles(1, 2)', _('Too many input arguments.'), 'Nelson:narginchk:tooManyInputs');
close(f2);
close(f);
%=============================================================================
