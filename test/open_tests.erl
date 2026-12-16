-module(open_tests).

-include_lib("eunit/include/eunit.hrl").

open_test_() ->
  case os:type() of
    {unix, darwin} ->
      {skip, "Skipping macOS-incompatible tests"};
    _ ->
      [
        missing_file_without_create_test_t(),
        missing_dir_with_create_test_t(),
        zero_len_create_leaves_no_file_test_t()
      ]
  end.

unique_path(Name) ->
  "/tmp/emmap_open_" ++ integer_to_list(erlang:unique_integer([positive])) ++ "_" ++ Name.

missing_file_without_create_test_t() ->
  Path = unique_path("no_create.bin"),
  ?_test(begin
    ?assertEqual({error, "Missing 'create' option"},
                 emmap:open(Path, 0, 16, [write, shared])),
    ?assertNot(filelib:is_file(Path))
  end).

missing_dir_with_create_test_t() ->
  Path = "/tmp/emmap_no_such_dir_" ++ integer_to_list(erlang:unique_integer([positive]))
         ++ "/file.bin",
  ?_test(begin
    %% ENOENT from the parent directory is not a "missing create option" error
    ?assertNotEqual({error, "Missing 'create' option"},
                    emmap:open(Path, 0, 16, [create, write, shared])),
    ?assertMatch({error, _}, emmap:open(Path, 0, 16, [create, write, shared]))
  end).

zero_len_create_leaves_no_file_test_t() ->
  Path = unique_path("zero_len.bin"),
  ?_test(begin
    ?assertMatch({error, _}, emmap:open(Path, 0, 0, [create, write, shared])),
    ?assertNot(filelib:is_file(Path))
  end).
