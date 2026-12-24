(** The CA certificates that the drivers trust by default. For httpc's
    drivers, not for programs: it may change in any version. *)

val authenticator :
  trust_anchors:(unit -> (string, [ `Msg of string ]) result) ->
  now:(unit -> Ptime.t option) ->
  unit ->
  (X509.Authenticator.t, [ `Msg of string ]) result
(** [authenticator ~trust_anchors ~now ()] trusts the certificates of the
    PEM text that [trust_anchors ()] returns (the drivers give
    [Ca_certs.trust_anchors]), and those of the files in the directories
    that the environment variable [SSL_CERT_DIR] lists, separated by [:],
    or [;] on Windows, as OpenSSL reads it. Either may be missing, but not
    both. A certificate that x509 does not read is skipped. [now] is the
    time against which certificates are checked. *)
