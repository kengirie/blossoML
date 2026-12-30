let () =
  Random.self_init ();
  Alcotest.run "Blossom Core" [
    "Integrity", Test_integrity.tests;
    "Policy", Test_policy.tests;
    "Auth", Test_auth.tests;
    "BIP340", Test_bip340.tests;
    "Http_response", Test_http_response.tests;
    "Mime_detect", Test_mime_detect.tests;
    "Content_type", Test_content_type.tests;
    "Nostr_event", Test_nostr_event.tests;
    "Nostr_signer", Test_nostr_signer.tests;
    "Mirror", Test_mirror.tests;
    "Report", Test_report.tests;
    "Range", Test_range.tests;
    "Request_body", Test_request_body.tests;
    "Stall_guard", Test_stall_guard.tests;
    "Keyed_lock", Test_keyed_lock.tests;
    "Blossom_db", Test_blossom_db.tests;
    "Blob_service", Test_blob_service.tests;
    "Http_server", Test_http_server.tests;
  ]
