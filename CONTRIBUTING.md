# Contributing guidelines

## Reporting issues
- Please check if there are no similar [open](https://github.com/bearmug/erlang-pure-migrations/issues)
or [recently closed](https://github.com/bearmug/erlang-pure-migrations/issues?q=is%3Aissue+is%3Aclosed+sort%3Aupdated-desc)
issues.
- Feel free to report and discuss new one. You will be suggested with pre-populated template on it.

## Contributing code
You are more than welcome to implement new features of fix existing issues! Here is the check list to make this
process as smooth as possible:
- [ ] ensure your work is related to some [open issue](https://github.com/bearmug/erlang-pure-migrations/issues), create one otherwise
- [ ] fork repo to your github profile and create feature/bugfix branch
- [ ] as a sanity check, you may want to run `make docker-local` (Docker only) or `make local` (Erlang/OTP and
      rebar3 installed locally), if passed - you are good to go with further steps. In case of failure you may
      want to check development pre-requisites like:
      
    - [ ] Docker installed, [instruction](https://github.com/bearmug/cfg-init/blob/master/cfg-tools-docker.sh) to make it happen
    - [ ] for `make local` only: Erlang/OTP 27 or newer, [rebar3](https://rebar3.org) on the `PATH` and a C/C++
    compiler (the test-only `stringprep` dependency of `p1_pgsql` builds a NIF)
    - [ ] Ensure there are no services running at default PostreSQL(5432)/MySQL(3306) ports on 127.0.0.1. Those are
    in use for docker-based integration test.
- [ ] produce code change :) 
- [ ] ensure with the same `make docker-local` / `make local` task that new code is compliant with:
    - [ ] code coverage requirements, related `make cover` sub-task is built-in to the pipeline
    - [ ] code formatting conventions of the surrounding code
    - [ ] there are no dialyzer/linter alerts, related sub-task is `make code-checks`
- [ ] submit your change as a pull-request, code quality checks to be done and reported there automatically   
