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
% Without a desktop or browser front end nothing is chosen: the result is 0.
asserts.isequal(nargin('uigetdir'), -1);
asserts.isequal(nargout('uigetdir'), 1);
%=============================================================================
asserts.checkerror('[a, b] = uigetdir()', _('Too many output arguments.'));
asserts.checkerror('uigetdir(''.'', ''title'', 3)', _('Too many input arguments.'));
typeError = _('Wrong type for argument #%d: %s expected.');
asserts.checkerror('uigetdir(1)', sprintf(typeError, 1, 'string'));
asserts.checkerror('uigetdir(''.'', 1)', sprintf(typeError, 2, 'string'));
%=============================================================================
asserts.isequal(uigetdir(), 0);
asserts.isequal(uigetdir(tempdir()), 0);
asserts.isequal(uigetdir(tempdir(), 'Select a folder'), 0);
asserts.isequal(uigetdir("", ""), 0);
%=============================================================================
