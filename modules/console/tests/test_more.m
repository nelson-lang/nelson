%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
cleanup = onCleanup(@() more('off'));
%=============================================================================
asserts.isequal(nargin('more'), 1);
asserts.isequal(nargout('more'), 0);
%=============================================================================
more on
more off
more('on');
more("off");
more(10);
more(int32(5));
more off
%=============================================================================
% without argument, the state is toggled
more
more
%=============================================================================
% redirected output is never paged
more(1);
R = evalc('disp((1:5)'')');
asserts.isequal(numel(strfind(R, newline)), numel(strfind(evalc('more off; disp((1:5)'')'), newline)));
%=============================================================================
msg = _('Argument must be ''on'', ''off'' or a positive integer number of lines.');
asserts.throws('more(''abc'')', msg);
asserts.throws('more(''ON'')', msg);
asserts.throws('more(0)', msg);
asserts.throws('more(-1)', msg);
asserts.throws('more(2.5)', msg);
asserts.throws('more(Inf)', msg);
asserts.throws('more([1 2])', msg);
asserts.throws('more({})', msg);
try
  more(0);
catch ME
  asserts.isequal(ME.identifier, 'Nelson:console:invalidPagingState');
end
%=============================================================================
