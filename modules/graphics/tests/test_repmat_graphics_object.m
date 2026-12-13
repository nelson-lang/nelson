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
% repmat of a graphics object tiles the same object and keeps its class.
%=============================================================================
g = groot();
R = repmat(g, 2, 3);
assert_isequal(class(R), class(g));
assert_isequal(size(R), [2 3]);
assert_istrue(all(R == g, 'all'));
assert_isequal(size(repmat(g, [1 2 2])), [1 2 2]);
E = repmat(g, 0, 1);
assert_isequal(class(E), class(g));
assert_isequal(size(E), [0 1]);
%=============================================================================
