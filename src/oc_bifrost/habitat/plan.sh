HAB_REFRESH_CHANNEL="LTS-2024"
pkg_name=oc_bifrost
pkg_origin=chef
pkg_license=('Apache-2.0')
pkg_maintainer="The Chef Server Maintainers <support@chef.io>"
pkg_deps=(
  core/erlang29
  core/cacerts
  core/coreutils
  core/curl
  core/gcc-libs
  core/sqitch
  core/postgresql14-client
  )
pkg_build_deps=(core/make core/git core/gcc)
pkg_bin_dirs=(bin)
pkg_description="Erlang implementation of the Chef Server's Auth system."
pkg_upstream_url="https://github.com/chef/chef-server"
pkg_exports=(
  [port]="port"
)
pkg_exposes=(port)

pkg_binds_optional=(
  [database]="port"
  [chef-server-ctl]="secrets"
)

pkg_version() {
  cat "$PLAN_CONTEXT/../../../VERSION"
}

do_before() {
  do_default_before
  if [ ! -f "$PLAN_CONTEXT/../../../VERSION" ]; then
    exit_with "Cannot find VERSION file! You must run \"hab studio enter\" from the chef-server project root." 56
  fi
  update_pkg_version
}

do_unpack() {
  # Copy everything over to the cache path so we don't write out our compiled
  # deps into the working directory, but into the cache directory.
  mkdir -p "$HAB_CACHE_SRC_PATH/$pkg_dirname"
  cp -R "$PLAN_CONTEXT/../"* "$HAB_CACHE_SRC_PATH/$pkg_dirname"
}

do_prepare() {
  # The `/usr/bin/env` path is hardcoded in jiffy, so we'll add a symlink since fix_interpreter won't work.
  if [[ ! -r /usr/bin/env ]]; then
    ln -sv "$(pkg_path_for coreutils)/bin/env" /usr/bin/env
    _clean_env=true
  fi

  # Need this for enterprise_ctl to compile with an old version of rebar
  build_line "Setting PATH=$PATH:$HAB_CACHE_SRC_PATH/$pkg_dirname"
  export PATH=$PATH:"$HAB_CACHE_SRC_PATH/$pkg_dirname"

  build_line "RELX_OUTPUT_DIR=$pkg_prefix"
  export RELX_OUTPUT_DIR=$pkg_prefix

  export DEBUG=1

  local ca_bundle="$(pkg_path_for core/cacerts)/ssl/certs/cacert.pem"
  if [[ ! -r "$ca_bundle" ]]; then
    exit_with "Cannot read CA certificate bundle: $ca_bundle" 1
  fi

  git config --global http.sslCAInfo "$ca_bundle"

  # Rebar3's TLS loader reads the home config directly, ignoring REBAR_GLOBAL_CONFIG_DIR.
  local rebar_config_dir="$HOME/.config/rebar3"
  mkdir -p "$rebar_config_dir"
  printf '{ssl_cacerts_path, "%s"}.\n' "$ca_bundle" \
    > "$rebar_config_dir/rebar.config"
  build_line "Configured Rebar3 CA certificate bundle: $ca_bundle"
}


do_build() {
  export REL_VERSION=$pkg_version
  make omnibus
}

do_install() {
  cp -rv "_build/default/rel/oc_bifrost/"* "${pkg_prefix}"
  cp -R "$HAB_CACHE_SRC_PATH/$pkg_dirname/schema" "$pkg_prefix"
}

do_check() {
  make
}

do_end() {
  # Clean up the `env` link, if we set it up.
  if [[ -n "$_clean_env" ]]; then
    rm -fv /usr/bin/env
  fi
}
