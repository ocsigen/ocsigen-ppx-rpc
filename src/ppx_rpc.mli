(** The [let%rpc] PPX rewriter.

    Linking this module registers the [rpc] transformation and its command-line
    options with the ppxlib driver. See {{!page-index}the package documentation}
    for the syntax and the build setup.

    The references below hold the configuration set by the command-line
    options. A custom PPX driver can set them before running the driver, but
    the options are the preferred way. *)

val raw : bool ref
(** Do not insert any Ocsigen Start session wrapper. Prefer the option
    [--rpc-raw]. Default: [false]. Ignored when {!cache} is set. *)

val cache : bool ref
(** Insert caching directives (for internal use at Be Sport). Only for
    [let%rpc], which then needs a return type annotation; the generated code
    uses [Bs_proxy] and [[%derive.caching]]. Prefer the option [--rpc-cache].
    Default: [false]. *)

val internal : bool ref
(** Use the short module names of Ocsigen Start's own modules, for compiling
    Ocsigen Start itself. Prefer the option [--rpc-internal]. Default: [false].
*)
