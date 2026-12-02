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
% Same scenarios as the desktop test, with the evaluator on the GUI thread: the
% queued callback runs inside drawnow, figure, waitfor and pause.
run([modulepath('graphics', 'tests'), '/test_drawnow_in_callback_queue_gui.m']);
%=============================================================================
