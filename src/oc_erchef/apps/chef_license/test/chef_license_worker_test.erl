-module(chef_license_worker_test).

-include_lib("eunit/include/eunit.hrl").

-export([]).

-define(DEFAULT_FILE_PATH, "/tmp/lic").

-define(DEFAULT_CONFIG, []).

get_commercial_license()->
    <<"{\"command\":\"chef-automate license status --result-json /tmp/string3\",\"status\":\"OK\",\"error_code\":0,\"error_description\":\"\",\"error_cause\":\"\",\"error_stack_trace\":\"\",\"error_recovery\":\"\",\"error_type\":\"\",\"result\":{\"set\":true,\"license_id\":\"6541d90a-2ed0-4d64-9861-c20fc21a3093\",\"customer_name\":\"janshahid.shaik@progress.com\",\"expiration_date\":{\"seconds\":1835689599},\"deployment_id\":\"fa7cce37-d8b3-4542-ad38-2e587a05faec\",\"deployment_type\":\"Standalone\",\"license_type\":\"commercial\",\"deployment_at\":{\"seconds\":1727169083}}}">>.

get_commercial_license_expired()->
    <<"{\"command\":\"chef-automate license status --result-json /tmp/string3\",\"status\":\"OK\",\"error_code\":0,\"error_description\":\"\",\"error_cause\":\"\",\"error_stack_trace\":\"\",\"error_recovery\":\"\",\"error_type\":\"\",\"result\":{\"set\":true,\"license_id\":\"6541d90a-2ed0-4d64-9861-c20fc21a3093\",\"customer_name\":\"janshahid.shaik@progress.com\",\"expiration_date\":{\"seconds\":1635689599},\"deployment_id\":\"fa7cce37-d8b3-4542-ad38-2e587a05faec\",\"deployment_type\":\"Standalone\",\"license_type\":\"commercial\",\"deployment_at\":{\"seconds\":1727169083}}}">>.

get_commercial_grace_license()->
    <<"{\"command\":\"chef-automate license status --result-json /tmp/string3\",\"status\":\"OK\",\"error_code\":0,\"error_description\":\"\",\"error_cause\":\"\",\"error_stack_trace\":\"\",\"error_recovery\":\"\",\"error_type\":\"\",\"result\":{\"set\":true,\"grace_period\":true,\"license_id\":\"6541d90a-2ed0-4d64-9861-c20fc21a3093\",\"customer_name\":\"janshahid.shaik@progress.com\",\"expiration_date\":{\"seconds\":1635689599},\"deployment_id\":\"fa7cce37-d8b3-4542-ad38-2e587a05faec\",\"deployment_type\":\"Standalone\",\"license_type\":\"commercial\",\"deployment_at\":{\"seconds\":1727169083}}}">>.

get_trail_license()->
    <<"{\"command\":\"chef-automate license status --result-json /tmp/string3\",\"status\":\"OK\",\"error_code\":0,\"error_description\":\"\",\"error_cause\":\"\",\"error_stack_trace\":\"\",\"error_recovery\":\"\",\"error_type\":\"\",\"result\":{\"set\":true,\"grace_period\":true,\"license_id\":\"6541d90a-2ed0-4d64-9861-c20fc21a3093\",\"customer_name\":\"janshahid.shaik@progress.com\",\"expiration_date\":{\"seconds\":1835689599},\"deployment_id\":\"fa7cce37-d8b3-4542-ad38-2e587a05faec\",\"deployment_type\":\"Standalone\",\"license_type\":\"trail\",\"deployment_at\":{\"seconds\":1727169083}}}">>.

get_trail_license_expired()->
    <<"{\"command\":\"chef-automate license status --result-json /tmp/string3\",\"status\":\"OK\",\"error_code\":0,\"error_description\":\"\",\"error_cause\":\"\",\"error_stack_trace\":\"\",\"error_recovery\":\"\",\"error_type\":\"\",\"result\":{\"set\":true,\"grace_period\":true,\"license_id\":\"6541d90a-2ed0-4d64-9861-c20fc21a3093\",\"customer_name\":\"janshahid.shaik@progress.com\",\"expiration_date\":{\"seconds\":1635689599},\"deployment_id\":\"fa7cce37-d8b3-4542-ad38-2e587a05faec\",\"deployment_type\":\"Standalone\",\"license_type\":\"trail\",\"deployment_at\":{\"seconds\":1727169083}}}">>.

license_test()->
    meck:new(chef_sql, [non_strict]),
    meck:expect(chef_sql, select_rows, fun(_) -> not_found end),
    meck:new(file, [passthrough, unstick]),
    OriginalPath = os:getenv("PATH"),
    TempDir = filename:join(os:getenv("TMPDIR", "/tmp"),
                            "chef-license-test-" ++ integer_to_list(erlang:unique_integer([positive]))),
    Executable = filename:join(TempDir, "chef-automate"),
    ok = file:make_dir(TempDir),
    try
        true = os:putenv("PATH", filename:join(TempDir, "missing") ++ ":" ++ TempDir),
        set_license(get_commercial_license_expired()),
        application:start(chef_license),
        ?assertMatch({valid_license, _, _, _, _, _, _}, chef_license_worker:get_license()),
        ?assertNot(meck:called(file, read_file, [?DEFAULT_FILE_PATH])),

        create_automate(Executable),
        refresh_license(),
        ?assertMatch({commercial_expired, _, _, _, _, _, _}, chef_license_worker:get_license()),

        ok = file:delete(Executable),
        refresh_license(),
        ?assertMatch({valid_license, undefined, undefined, undefined, undefined, undefined, undefined},
                     chef_license_worker:get_license()),

        create_automate(Executable),
        refresh_license(),
        ?assertMatch({commercial_expired, _, _, _, _, _, _}, chef_license_worker:get_license()),

        set_license(get_commercial_license()),
        refresh_license(),
        ?assertMatch({valid_license, _, _, _, _, _, _}, chef_license_worker:get_license()),

        set_license(get_commercial_grace_license()),
        refresh_license(),
        ?assertMatch({commercial_grace_period, _, _, _, _, _, _}, chef_license_worker:get_license()),

        set_license(get_trail_license()),
        refresh_license(),
        ?assertMatch({valid_license, _, _, _, _, _, _}, chef_license_worker:get_license()),

        set_license(get_trail_license_expired()),
        refresh_license(),
        ?assertMatch({trial_expired_expired, _, _, _, _, _, _}, chef_license_worker:get_license()),

        set_license_result({error, enoent}),
        refresh_license(),
        ?assertMatch({valid_license, _, _, [_ | _], _, <<>>, <<>>}, chef_license_worker:get_license())
    after
        application:stop(chef_license),
        meck:unload(file),
        meck:unload(chef_sql),
        case OriginalPath of
            false -> os:unsetenv("PATH");
            _ -> os:putenv("PATH", OriginalPath)
        end,
        file:delete(Executable),
        file:del_dir(TempDir)
    end.

create_automate(Path) ->
    ok = file:write_file(Path, <<"#!/bin/sh\nexit 0\n">>),
    ok = file:change_mode(Path, 8#700).

set_license(License) ->
    set_license_result({ok, License}).

set_license_result(Result) ->
    meck:expect(file, read_file,
                fun(?DEFAULT_FILE_PATH) -> Result;
                   (Path) -> meck:passthrough([Path])
                end).

refresh_license()->
    erlang:send(chef_license_worker, check_license).

