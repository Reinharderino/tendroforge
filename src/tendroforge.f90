!> Punto de entrada: `use tendroforge` da acceso a toda la API pública.
module tendroforge
  use tendroforge_app, only: app_t, handler_i, job_handler_i, job_t, middleware_i, next_t, route_info_t, AUTHENTICATED
  use tendroforge_jobs, only: enqueue_job, run_next_job
  use tendroforge_api_docs, only: use_api_docs, API_DOCS_PATH, API_DOCS_PERMISSION
  use tendroforge_admin, only: use_admin, ADMIN_ROLE
  use tendroforge_admin_panel, only: use_admin_panel
  use tendroforge_audit, only: audit, audit_system
  use tendroforge_assets, only: use_assets, ASSETS_PATH
  use tendroforge_api_clients, only: assign_client_role, create_api_client, disable_api_client, remove_client_role, &
                                     rotate_client_secret, use_api_clients
  use tendroforge_auth, only: assign_role, change_password, create_user, csrf_token, current_user_id, define_role, &
                              grant_permission, &
                              has_permission, login, logout, remove_role, revoke_sessions, use_sessions, &
                              MIN_PASSWORD_LENGTH, SESSION_COOKIE
  use tendroforge_config, only: config_t, load_config
  use tendroforge_connect, only: connect_add, connect_decode, connect_fail, connect_inner_request, connect_rest_body, &
                                 CONTENT_JSON, CONTENT_PROTO
  use tendroforge_cors, only: use_cors
  use tendroforge_database, only: db_begin, db_commit, db_execute, db_query, db_rollback, result_t, sql_params_t, &
                                  use_database
  use tendroforge_entity, only: error_response, json_add, like_pattern, load_timestamp, load_value, read_field, &
                                read_filter, read_key, &
                                read_object, read_page, respond_error, set_value
  use tendroforge_error, only: error_t, fail
  use tendroforge_fields, only: fields_t
  use tendroforge_health, only: add_readiness_check, register_health, service_ready
  use tendroforge_host, only: host_t, service_t, PHASE_EDGE, PHASE_DATA, PHASE_IDENTITY, PHASE_ROUTES, PHASE_DOCS, PHASE_FINAL
  use tendroforge_http, only: request_t, response_t
  use tendroforge_json, only: json_member, json_new, json_object_t, json_parse, json_t, json_value_t, json_writer_t, to_json
  use tendroforge_log, only: log_error, log_info
  use tendroforge_oidc, only: use_oidc
  use tendroforge_pages, only: action_notice, cell, entity_error_page, entity_form, entity_page, filter_field, &
                               form_field, form_value, input_field, layout_i, link_to, load_options, notice_html, &
                               option_cell, pager, static_field, read_entity_form, set_page_layout
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_protobuf, only: pb_reader_t, pb_writer_t
  use tendroforge_query, only: changes_t, column_t, condition_t, query_t, table_t, db_delete, db_fetch, db_insert, &
                               db_update, ilike, is_not_null, is_null, like, operator(==), operator(/=), &
                               operator(<), operator(<=), operator(>), operator(>=), operator(.and.), &
                               operator(.or.), operator(.not.)
  use tendroforge_rows, only: rows_t
  use tendroforge_server, only: run_server, served_routes
  use tendroforge_text, only: html_escape, json_string, string_t, to_text
  implicit none
  public
end module tendroforge
