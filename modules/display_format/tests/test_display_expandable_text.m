%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
R = evalc('nelson.display.internal.expandableText(''More'', ''Hidden'', [''Fallback'', char(10)]);');
asserts.isequal(R, ['Fallback', char(10)]);
%=============================================================================
handled = nelson.display.internal.expandableText('More', 'Hidden', '');
asserts.isfalse(handled);
%=============================================================================
