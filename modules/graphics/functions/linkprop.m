%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function hlink = linkprop(objects, names)
  % hlink = linkprop(objects, names) keeps the properties names of the graphics
  % objects equal while hlink exists: they start at the values of the first object,
  % and a value set on one object is set on the others.
  narginchk(2, 2);
  hlink = LinkPropObject(objects, names);
end
%=============================================================================
