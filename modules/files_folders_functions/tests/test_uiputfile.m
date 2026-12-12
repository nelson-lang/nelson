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
asserts.isequal(nargin('uiputfile'), -1);
asserts.isequal(nargout('uiputfile'), 3);
%=============================================================================
asserts.checkerror('[a, b, c, d] = uiputfile()', _('Too many output arguments.'));
typeError = _('Wrong type for argument #%d: %s expected.');
asserts.checkerror('uiputfile(struct())', sprintf(typeError, 1, 'string or cell'));
asserts.checkerror('uiputfile(''*.nh5'', 1)', sprintf(typeError, 2, 'string'));
asserts.checkerror('uiputfile(''*.nh5'', ''Save'', 3)', sprintf(typeError, 3, 'string'));
%=============================================================================
noDisplay = _('File dialogs require a graphical desktop, which is not available.');
asserts.checkerror('uiputfile()', noDisplay);
asserts.checkerror('[f, p] = uiputfile(''*.nh5'', ''Save results'', ''results.nh5'')', noDisplay);
%=============================================================================
