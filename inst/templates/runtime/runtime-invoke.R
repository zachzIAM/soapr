soap_build_envelope <- function(soap_version, target_namespace, headers = list()) {
  envelope <- xml2::xml_new_root(
    "soap:Envelope",
    "xmlns:soap" = soap_envelope_ns(soap_version),
    "xmlns:xsi" = "http://www.w3.org/2001/XMLSchema-instance",
    "xmlns:xsd" = "http://www.w3.org/2001/XMLSchema",
    "xmlns:tns" = target_namespace
  )

  if (length(headers) > 0L) {
    header_node <- xml2::xml_add_child(envelope, "soap:Header")
    for (h in headers) {
      xml2::xml_add_child(header_node, h)
    }
  }

  envelope
}

soap_invoke <- function(
  url,
  soap_version,
  op_name,
  op_meta,
  input_element,
  args,
  schema,
  headers = list(),
  config = NULL,
  transport,
  cookie_path = NULL,
  verbose = FALSE,
  target_namespace = "",
  element_form_default = "unqualified",
  attribute_form_default = "unqualified",
  target_namespace_prefix = "tns",
  serialize_fn = NULL,
  deserialize_fn,
  record_fn = NULL,
  call = parent.frame()
) {
  if (identical(op_meta$use, "encoded")) {
    soap_abort_wsdl(
      "Operation {.val {op_name}} uses rpc/encoded binding, which is not supported.",
      call = call
    )
  }
  resolved_headers <- soap_materialize_headers(headers, op_name = op_name, call = call)
  envelope <- soap_build_envelope(
    soap_version = soap_version,
    target_namespace = target_namespace,
    headers = resolved_headers
  )

  body <- xml2::xml_add_child(envelope, "soap:Body")
  op_input_key <- soap_first_nonempty(op_meta$input_element_qname, input_element)
  op_input_type <- soap_lookup_op_element_type(schema, op_input_key, fallback_name = input_element)
  op_tns <- if (
    !is.null(op_input_type$target_namespace) &&
      length(op_input_type$target_namespace) == 1L &&
      !is.na(op_input_type$target_namespace) &&
      nzchar(op_input_type$target_namespace)
  ) {
    op_input_type$target_namespace
  } else {
    target_namespace
  }
  op_node <- xml2::xml_add_child(body, input_element)
  xml2::xml_attr(op_node, "xmlns") <- op_tns

  arg_order <- if (!is.null(op_input_type$elements) && length(op_input_type$elements) > 0L) {
    intersect(names(op_input_type$elements), names(args))
  } else {
    names(args)
  }
  for (arg_name in arg_order) {
    arg_elem_def <- if (!is.null(op_input_type$elements)) op_input_type$elements[[arg_name]] else NULL
    if (is.function(serialize_fn)) {
      serialize_fn(op_node, arg_name, args[[arg_name]], elem_def = arg_elem_def)
    } else {
      soap_build_xml_node(
        parent = op_node,
        name = arg_name,
        value = args[[arg_name]],
        element_form_default = element_form_default,
        attribute_form_default = attribute_form_default,
        target_namespace = target_namespace,
        target_namespace_prefix = target_namespace_prefix,
        schema = schema,
        elem_def = arg_elem_def,
        call = call
      )
    }
  }

  action <- op_meta$action
  action_val <- if (is.null(action) || length(action) != 1L || is.na(action)) "" else action
  body_xml <- as.character(envelope)
  if (isTRUE(verbose)) {
    soap_log_request(
      soap_version = soap_version,
      endpoint = url,
      action = action_val,
      body_xml = body_xml
    )
  }

  req <- soap_build_request(
    url = url,
    action = action_val,
    soap_version = soap_version,
    body_xml = body_xml,
    config = config,
    cookie_path = cookie_path,
    call = call
  )
  req_headers <- unclass(req$headers)
  attr(req_headers, "redact") <- NULL

  last_request <- list(
    url = req$url,
    action = action_val,
    soap_version = soap_version,
    headers = req_headers,
    body = body_xml
  )
  last_response <- NULL
  if (is.function(record_fn)) {
    record_fn(last_request = last_request, last_response = NULL)
  }

  response <- transport(req)
  parsed_xml <- tryCatch(soap_deserialize_response(response), error = function(e) NULL)
  last_response <- list(
    response = response,
    xml = parsed_xml
  )
  if (is.function(record_fn)) {
    record_fn(last_request = last_request, last_response = last_response)
  }

  soap_handle_fault(response, doc = parsed_xml, call = call)
  content <- if (!is.null(parsed_xml)) parsed_xml else soap_deserialize_response(response, call = call)
  if (isTRUE(verbose)) {
    soap_log_response(soap_version = soap_version, response = response, content = content)
  }

  out_elem <- soap_first_nonempty(op_meta$output_element_qname, op_meta$output_element)
  soap_extract_response_object(
    content = content,
    schema = schema,
    deserialize_fn = deserialize_fn,
    output_element = out_elem
  )
}
