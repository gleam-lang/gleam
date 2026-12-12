%% SPDX-License-Identifier: Apache-2.0
%% SPDX-FileCopyrightText: 2026 The Gleam contributors

%% A minimal OTP application callback module, used by the `otp_release`
%% export integration test as the package's `application_start_module`.
%% `gleam export otp-release` requires a real `start/2` rather than a
%% blocking `main` function, since the release boots through a boot
%% script instead of an `-eval` call to `main`.
-module(otp_release_test_app).
-export([start/2, stop/1]).

start(_StartType, _StartArgs) ->
    Pid = spawn_link(fun loop/0),
    {ok, Pid}.

stop(_State) ->
    ok.

loop() ->
    receive
        _ -> loop()
    end.
