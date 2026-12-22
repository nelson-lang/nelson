%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('license'), -1);
asserts.isequal(nargout('license'), -1);
%=============================================================================
license();
%=============================================================================
a = license();
asserts.istrue(strcmp(a, 'GNU Lesser General Public License v3.0') || strcmp(a, 'GNU General Public License v3.0'))
%=============================================================================
[a, b] = license();
asserts.istrue(strcmp(a, 'GNU Lesser General Public License v3.0') || strcmp(a, 'GNU General Public License v3.0'))
asserts.istrue(ischar(b));
asserts.istrue(length(b) > 100);
%=============================================================================
asserts.isequal(license('test', 'Nelson'), 1);
asserts.isequal(license('test', "core"), 1);
asserts.isequal(license('test', 'not_an_existing_feature'), 0);
[tf, msg] = license('checkout', 'core');
asserts.isequal(tf, 1);
asserts.isequal(msg, '');
[tf, msg] = license('checkout', 'not_an_existing_feature');
asserts.isequal(tf, 0);
asserts.isequal(msg, sprintf(_('Feature ''%s'' is not available.'), 'not_an_existing_feature'));
asserts.checkerror('license(''test'')', _('A feature name is expected.'));
asserts.checkerror('license(''test'', 3)', _('A feature name is expected.'));
asserts.checkerror('license(''other'')', _('Option must be ''test'' or ''checkout''.'));
%=============================================================================
