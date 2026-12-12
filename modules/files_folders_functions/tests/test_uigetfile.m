%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--CLI MODE-->
%=============================================================================
% Without a desktop or browser front end the file chooser reports it.
asserts.isequal(nargin('uigetfile'), -1);
asserts.isequal(nargout('uigetfile'), 3);
%=============================================================================
asserts.checkerror('[a, b, c, d] = uigetfile()', _('Too many output arguments.'));
typeError = _('Wrong type for argument #%d: %s expected.');
asserts.checkerror('uigetfile(1)', sprintf(typeError, 1, 'string or cell'));
asserts.checkerror('uigetfile(''*.m'', 2)', sprintf(typeError, 2, 'string'));
asserts.checkerror('uigetfile(''*.m'', ''Open'', {1})', sprintf(typeError, 3, 'string'));
%=============================================================================
noDisplay = _('File dialogs require a graphical desktop, which is not available.');
asserts.checkerror('uigetfile()', noDisplay);
asserts.checkerror('[f, p, i] = uigetfile(''*.csv'', ''Open data'', tempdir())', noDisplay);
asserts.checkerror('uigetfile({''*.m'', ''Scripts''; ''*.*'', ''All files''})', noDisplay);
asserts.checkerror('uigetfile("*.m", "Open", "")', noDisplay);
asserts.checkerror('uigetfile('''', '''')', noDisplay);
%=============================================================================
