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
f = figure('Visible', 'off');
p = uipanel(f);
b = uicontrol(p, 'Style', 'pushbutton');
e = uicontrol(f, 'Style', 'edit');
d = guidata(b);
assert_isequal(d, []);
% the data lives on the figure that holds the object
guidata(b, struct('a', 1));
d = guidata(f);
assert_isequal(d.a, 1);
d = guidata(e);
assert_isequal(d.a, 1);
guidata(f, 42);
assert_isequal(guidata(b), 42);
assert_istrue(isappdata(f, 'UsedByGUIData_m'));
ax = axes(f);
l = plot(ax, 1:3);
assert_isequal(guidata(l), 42);
%=============================================================================
msg = _('Object must be a figure or one of its descendants.');
assert_checkerror('guidata(0)', msg, 'Nelson:guidata:invalidInput');
assert_checkerror('guidata(groot, 1)', msg, 'Nelson:guidata:invalidInput');
assert_checkerror('guidata(''abc'')', msg, 'Nelson:guidata:invalidInput');
assert_checkerror('guidata()', _('Not enough input arguments.'), 'Nelson:narginchk:notEnoughInputs');
assert_checkerror('guidata(b, 1, 2)', _('Too many input arguments.'), 'Nelson:narginchk:tooManyInputs');
assert_checkerror('x = guidata(b, 1);', _('Too many output arguments.'), 'Nelson:nargoutchk:tooManyOutputs');
close(f);
%=============================================================================
