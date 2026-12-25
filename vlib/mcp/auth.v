module mcp

import crypto.rand
import crypto.rsa
import crypto.sha256
import encoding.base64
import encoding.hex
import json2 as json
import net.http
import net.urllib
import time

// oauth_client_credentials_extension is the identifier of the MCP OAuth
// Client Credentials extension. A client declares it in the `extensions`
// member of its capabilities to enable machine-to-machine authentication.
pub const oauth_client_credentials_extension = 'io.modelcontextprotocol/oauth-client-credentials'

// enterprise_managed_authorization_extension is the identifier of the MCP
// Enterprise-Managed Authorization extension, the ID-JAG profile for
// enterprise single sign-on.
pub const enterprise_managed_authorization_extension = 'io.modelcontextprotocol/enterprise-managed-authorization'

// client_credentials_grant_type is the OAuth grant type of the client
// credentials flow.
pub const client_credentials_grant_type = 'client_credentials'

// jwt_bearer_grant_type is the RFC 7523 grant type an ID-JAG is redeemed with.
pub const jwt_bearer_grant_type = 'urn:ietf:params:oauth:grant-type:jwt-bearer'

// token_exchange_grant_type is the RFC 8693 grant type an ID-JAG is requested with.
pub const token_exchange_grant_type = 'urn:ietf:params:oauth:grant-type:token-exchange'

// jwt_bearer_client_assertion_type is the client assertion type of a
// private_key_jwt authenticated request (RFC 7523 section 2.2).
pub const jwt_bearer_client_assertion_type = 'urn:ietf:params:oauth:client-assertion-type:jwt-bearer'

// id_jag_token_type is the token type URN of an Identity Assertion JWT
// Authorization Grant.
pub const id_jag_token_type = 'urn:ietf:params:oauth:token-type:id-jag'

// id_token_token_type is the subject token type of an OpenID Connect ID token.
pub const id_token_token_type = 'urn:ietf:params:oauth:token-type:id_token'

// refresh_token_token_type is the subject token type of a refresh token.
pub const refresh_token_token_type = 'urn:ietf:params:oauth:token-type:refresh_token'

// id_jag_grant_profile is the grant profile an authorization server lists in
// `authorization_grant_profiles_supported` when it accepts ID-JAGs.
pub const id_jag_grant_profile = 'urn:ietf:params:oauth:grant-profile:id-jag'

// id_jag_typ is the `typ` claim of an Identity Assertion JWT Authorization Grant.
pub const id_jag_typ = 'oauth-id-jag+jwt'

// client_secret_post sends the client secret in the token request body.
pub const client_secret_post = 'client_secret_post'

// client_secret_basic sends the client secret with HTTP Basic authentication.
pub const client_secret_basic = 'client_secret_basic'

// private_key_jwt authenticates the client with a signed JWT assertion.
pub const private_key_jwt = 'private_key_jwt'

// AuthProvider supplies the bearer token of streamable HTTP requests. The
// HTTP transport asks for a token before every request and refreshes it once
// when a request is answered with HTTP 401.
pub interface AuthProvider {
mut:
	// access_token returns a valid bearer token, fetching one when the cache
	// is empty or expired.
	access_token() !string
	// refresh_token discards the cached token and obtains a new one.
	refresh_token() !string
}

// AuthExtensions selects the authorization extensions an MCP client declares
// in its capabilities.
@[params]
pub struct AuthExtensions {
pub:
	oauth_client_credentials         bool
	enterprise_managed_authorization bool
}

// capabilities renders the client capabilities object declaring the selected
// authorization extensions. An extension with no settings encodes as `{}`.
pub fn (ext AuthExtensions) capabilities() string {
	mut entries := []string{}
	if ext.oauth_client_credentials {
		entries << '"${oauth_client_credentials_extension}":{}'
	}
	if ext.enterprise_managed_authorization {
		entries << '"${enterprise_managed_authorization_extension}":{}'
	}
	if entries.len == 0 {
		return '{}'
	}
	return '{"extensions":{${entries.join(',')}}}'
}

// OAuthTokenResponse is an OAuth 2.0 token endpoint response.
pub struct OAuthTokenResponse {
pub:
	access_token      string
	token_type        string
	expires_in        int
	refresh_token     string
	scope             string
	issued_token_type string
	// issuer is the RFC 9207 `iss` parameter, when the server returned one.
	issuer string @[json: iss]
}

// OAuthError is an OAuth 2.0 error response (RFC 6749 section 5.2).
pub struct OAuthError {
pub:
	error             string
	error_description string
	error_uri         string
}

// parse_token_response decodes a token endpoint response. It rejects a
// response without an access token, and one whose RFC 9207 `iss` parameter
// contradicts `expected_issuer` when both are set.
pub fn parse_token_response(body string, expected_issuer string) !OAuthTokenResponse {
	response := json.decode_standard[OAuthTokenResponse](body.trim_space()) or {
		return error('mcp.oauth: malformed token response: ${err}')
	}
	if response.access_token == '' {
		return error('mcp.oauth: token response has no access_token')
	}
	if response.issuer != '' && expected_issuer != '' && response.issuer != expected_issuer {
		return error('mcp.oauth: token response iss `${response.issuer}` does not match the expected issuer `${expected_issuer}`')
	}
	return response
}

// token_expiry converts an `expires_in` lifetime into an absolute expiry with
// a safety margin, so a token is not used in the last moments of its life. A
// nonpositive lifetime returns 0, meaning "no known expiry": the token stays
// cached until the server rejects it.
fn token_expiry(expires_in int) i64 {
	if expires_in <= 0 {
		return 0
	}
	margin := if expires_in > 60 { 30 } else { expires_in / 10 }
	return time.now().unix() + expires_in - margin
}

fn token_is_fresh(token string, expiry i64) bool {
	if token == '' {
		return false
	}
	return expiry == 0 || time.now().unix() < expiry
}

// OAuthClientCredentials is the OAuth 2.1 client credentials flow of the MCP
// OAuth Client Credentials extension: a machine-to-machine grant with no user
// interaction. The client authenticates with a client secret or with a
// private_key_jwt assertion, and receives a bearer token for the MCP server
// named by `resource`.
//
// `token_endpoint` may be left empty when `issuer` is set: the token endpoint
// is then read from the authorization server metadata of the issuer.
pub struct OAuthClientCredentials {
pub mut:
	// token_endpoint is the authorization server token endpoint.
	token_endpoint string
	// issuer is the authorization server issuer identifier, used to discover
	// the token endpoint and to validate the RFC 9207 `iss` response parameter.
	issuer        string
	client_id     string
	client_secret string
	// resource is the MCP server the token is requested for (RFC 8707).
	resource string
	// scope is the space separated scope list to request.
	scope string
	// private_key_pem enables private_key_jwt client authentication when set.
	private_key_pem string
	// signing_alg is the JWT signing algorithm of the client assertion.
	// Only RS256 is implemented.
	signing_alg string = 'RS256'
	// key_id, when set, is the `kid` JWT header of the client assertion.
	key_id string
	// assertion_issuer and assertion_subject override the `iss` and `sub`
	// claims of the client assertion; both default to `client_id`.
	assertion_issuer  string
	assertion_subject string
	// auth_method selects how the client secret is sent: client_secret_post
	// (the default) puts it in the request body, client_secret_basic uses HTTP
	// Basic authentication.
	auth_method string = client_secret_post
	// cached_token and cached_expiry hold the last token this provider got.
	// They are shared by every copy of the provider that the transport holds.
	cached_token  string
	cached_expiry i64
}

// fetch_token requests a new access token from the token endpoint, caches it,
// and returns it.
pub fn (mut creds OAuthClientCredentials) fetch_token() !string {
	endpoint := creds.resolve_token_endpoint()!
	authentication := client_authentication(ClientAuthOptions{
		client_id:       creds.client_id
		client_secret:   creds.client_secret
		private_key_pem: creds.private_key_pem
		signing_alg:     creds.signing_alg
		key_id:          creds.key_id
		auth_method:     creds.auth_method
		audience:        endpoint
		issuer:          creds.assertion_issuer
		subject:         creds.assertion_subject
	})!
	mut fields := [['grant_type', client_credentials_grant_type]]
	if creds.resource != '' {
		fields << ['resource', creds.resource]
	}
	if creds.scope != '' {
		fields << ['scope', creds.scope]
	}
	token := post_token_request(endpoint, fields, authentication, creds.issuer)!
	creds.cached_token = token.access_token
	creds.cached_expiry = token_expiry(token.expires_in)
	return creds.cached_token
}

// access_token returns the cached token while it is valid and fetches a new
// one otherwise. It implements AuthProvider.
pub fn (mut creds OAuthClientCredentials) access_token() !string {
	if token_is_fresh(creds.cached_token, creds.cached_expiry) {
		return creds.cached_token
	}
	return creds.fetch_token()
}

// refresh_token discards the cached token and fetches a new one, which is what
// the transport does after a 401. It implements AuthProvider.
pub fn (mut creds OAuthClientCredentials) refresh_token() !string {
	creds.cached_token = ''
	creds.cached_expiry = 0
	return creds.fetch_token()
}

// resolve_token_endpoint returns the configured token endpoint, or discovers
// it from the issuer's authorization server metadata.
fn (creds &OAuthClientCredentials) resolve_token_endpoint() !string {
	if creds.token_endpoint != '' {
		return creds.token_endpoint
	}
	if creds.issuer != '' {
		metadata := fetch_authorization_server_metadata(creds.issuer)!
		if metadata.token_endpoint != '' {
			return metadata.token_endpoint
		}
		return error('mcp.oauth: the metadata of `${creds.issuer}` has no token_endpoint')
	}
	return error('mcp.oauth: OAuthClientCredentials needs a token_endpoint or an issuer to discover it from')
}

// IdentityAssertionJwtClaims is the claim set of an Identity Assertion JWT
// Authorization Grant (ID-JAG).
pub struct IdentityAssertionJwtClaims {
pub:
	typ       string
	jti       string
	iss       string
	sub       string
	email     string
	aud       string
	resource  string
	client_id string
	exp       i64
	iat       i64
	scope     string
}

// decode_identity_assertion_jwt decodes the claims of an ID-JAG. It checks the
// `typ` claim when present, but does not verify the signature: the resource
// authorization server is the party that validates the grant.
pub fn decode_identity_assertion_jwt(id_jag string) !IdentityAssertionJwtClaims {
	claims := json.decode_standard[IdentityAssertionJwtClaims](jwt_payload(id_jag)!) or {
		return error('mcp.oauth: malformed ID-JAG claims: ${err}')
	}
	if claims.typ != '' && claims.typ != id_jag_typ {
		return error('mcp.oauth: expected typ `${id_jag_typ}`, got `${claims.typ}`')
	}
	return claims
}

// IdentityAssertionAuthorizationGrant is the MCP Enterprise-Managed
// Authorization extension: an ID-JAG is obtained by token exchange at the
// enterprise identity provider, then redeemed for an MCP access token at the
// resource authorization server.
//
// The user first signs in to the identity provider with OpenID Connect or
// SAML. The resulting ID token (or a refresh token exchanged from a SAML
// assertion) is `subject_token`.
pub struct IdentityAssertionAuthorizationGrant {
pub mut:
	// idp_token_endpoint is the enterprise identity provider token endpoint
	// that issues the ID-JAG.
	idp_token_endpoint string
	// resource_token_endpoint is the MCP authorization server token endpoint
	// that accepts the ID-JAG.
	resource_token_endpoint string
	// audience is the issuer identifier of the resource authorization server.
	audience string
	// resource is the MCP server resource identifier (RFC 9728), when known.
	resource string
	// scope is the space separated scope list to request.
	scope string
	// subject_token is the ID token or refresh token of the single sign-on.
	subject_token string
	// subject_token_type is the URN type of subject_token.
	subject_token_type string = id_token_token_type
	// client_id and client_secret authenticate the client at the IdP and at
	// the resource authorization server.
	client_id     string
	client_secret string
	// private_key_pem enables private_key_jwt client authentication when set.
	private_key_pem string
	// signing_alg is the JWT signing algorithm of the client assertion.
	// Only RS256 is implemented.
	signing_alg string = 'RS256'
	// key_id, when set, is the `kid` JWT header of the client assertion.
	key_id string
	// auth_method selects how the client secret is sent: client_secret_post
	// (the default) or client_secret_basic.
	auth_method string = client_secret_post
	// cached_id_jag and cached_id_jag_expiry hold the last ID-JAG, and
	// cached_token and cached_token_expiry the last MCP access token.
	cached_id_jag        string
	cached_id_jag_expiry i64
	cached_token         string
	cached_token_expiry  i64
}

// request_id_jag performs the RFC 8693 token exchange that turns the SSO
// subject token into an ID-JAG, caches it, and returns it. `audience` must be
// the issuer identifier of the resource authorization server.
pub fn (mut grant IdentityAssertionAuthorizationGrant) request_id_jag() !string {
	if grant.idp_token_endpoint == '' {
		return error('mcp.oauth: ID-JAG exchange needs the IdP token endpoint')
	}
	if grant.audience == '' {
		return error('mcp.oauth: ID-JAG exchange needs the resource authorization server audience')
	}
	if grant.subject_token == '' {
		return error('mcp.oauth: ID-JAG exchange needs a subject token from single sign-on')
	}
	authentication := client_authentication(ClientAuthOptions{
		client_id:         grant.client_id
		client_secret:     grant.client_secret
		private_key_pem:   grant.private_key_pem
		signing_alg:       grant.signing_alg
		key_id:            grant.key_id
		auth_method:       grant.auth_method
		audience:          grant.idp_token_endpoint
		issuer:            grant.client_id
		subject:           grant.client_id
		include_client_id: true
	})!
	mut fields := [
		['grant_type', token_exchange_grant_type],
		['requested_token_type', id_jag_token_type],
		['audience', grant.audience],
	]
	if grant.resource != '' {
		fields << ['resource', grant.resource]
	}
	if grant.scope != '' {
		fields << ['scope', grant.scope]
	}
	fields << ['subject_token', grant.subject_token]
	fields << ['subject_token_type', normalize_subject_token_type(grant.subject_token_type)]
	token := post_token_request(grant.idp_token_endpoint, fields, authentication, '')!
	if token.issued_token_type != '' && token.issued_token_type != id_jag_token_type {
		return error('mcp.oauth: expected an ID-JAG, got `${token.issued_token_type}`')
	}
	grant.cached_id_jag = token.access_token
	grant.cached_id_jag_expiry = token_expiry(token.expires_in)
	return grant.cached_id_jag
}

// exchange_id_jag redeems an ID-JAG for an MCP access token with the RFC 7523
// JWT bearer grant, caches the token, and returns it.
pub fn (mut grant IdentityAssertionAuthorizationGrant) exchange_id_jag(id_jag string) !string {
	if grant.resource_token_endpoint == '' {
		return error('mcp.oauth: exchanging an ID-JAG needs the resource authorization server token endpoint')
	}
	claims := decode_identity_assertion_jwt(id_jag)!
	if claims.exp > 0 && claims.exp < time.now().unix() {
		return error('mcp.oauth: the ID-JAG expired at ${claims.exp}')
	}
	authentication := client_authentication(ClientAuthOptions{
		client_id:         grant.client_id
		client_secret:     grant.client_secret
		private_key_pem:   grant.private_key_pem
		signing_alg:       grant.signing_alg
		key_id:            grant.key_id
		auth_method:       grant.auth_method
		audience:          grant.resource_token_endpoint
		issuer:            grant.client_id
		subject:           grant.client_id
		include_client_id: true
	})!
	token := post_token_request(grant.resource_token_endpoint, [
		['grant_type', jwt_bearer_grant_type],
		['assertion', id_jag],
	], authentication, grant.audience)!
	grant.cached_token = token.access_token
	grant.cached_token_expiry = token_expiry(token.expires_in)
	return grant.cached_token
}

// fetch_token obtains an ID-JAG (reusing a fresh cached one) and exchanges it
// for an MCP access token.
pub fn (mut grant IdentityAssertionAuthorizationGrant) fetch_token() !string {
	id_jag := if token_is_fresh(grant.cached_id_jag, grant.cached_id_jag_expiry) {
		grant.cached_id_jag
	} else {
		grant.request_id_jag()!
	}
	return grant.exchange_id_jag(id_jag)
}

// access_token returns the cached MCP access token while it is valid and
// fetches a new one otherwise. It implements AuthProvider.
pub fn (mut grant IdentityAssertionAuthorizationGrant) access_token() !string {
	if token_is_fresh(grant.cached_token, grant.cached_token_expiry) {
		return grant.cached_token
	}
	return grant.fetch_token()
}

// refresh_token discards the cached ID-JAG and access token and fetches new
// ones. It implements AuthProvider.
pub fn (mut grant IdentityAssertionAuthorizationGrant) refresh_token() !string {
	grant.cached_id_jag = ''
	grant.cached_id_jag_expiry = 0
	grant.cached_token = ''
	grant.cached_token_expiry = 0
	return grant.fetch_token()
}

fn normalize_subject_token_type(subject_token_type string) string {
	trimmed := subject_token_type.trim_space()
	if trimmed == '' {
		return id_token_token_type
	}
	return trimmed
}

// AuthorizationServerMetadata is the subset of RFC 8414 authorization server
// metadata that the MCP authorization extensions read.
pub struct AuthorizationServerMetadata {
pub:
	issuer                                           string
	authorization_endpoint                           string
	token_endpoint                                   string
	jwks_uri                                         string
	registration_endpoint                            string
	scopes_supported                                 []string
	response_types_supported                         []string
	grant_types_supported                            []string
	token_endpoint_auth_methods_supported            []string
	token_endpoint_auth_signing_alg_values_supported []string
	authorization_grant_profiles_supported           []string
}

// supports_id_jag reports whether the authorization server accepts ID-JAGs,
// i.e. lists the ID-JAG grant profile in
// `authorization_grant_profiles_supported`.
pub fn (metadata AuthorizationServerMetadata) supports_id_jag() bool {
	return id_jag_grant_profile in metadata.authorization_grant_profiles_supported
}

// supports_private_key_jwt reports whether the authorization server accepts
// private_key_jwt client authentication.
pub fn (metadata AuthorizationServerMetadata) supports_private_key_jwt() bool {
	return private_key_jwt in metadata.token_endpoint_auth_methods_supported
}

// supports_client_secret_basic reports whether the authorization server
// accepts client_secret_basic client authentication.
pub fn (metadata AuthorizationServerMetadata) supports_client_secret_basic() bool {
	return client_secret_basic in metadata.token_endpoint_auth_methods_supported
}

// ProtectedResourceMetadata is the subset of RFC 9728 protected resource
// metadata that the MCP authorization extensions read.
pub struct ProtectedResourceMetadata {
pub:
	resource                 string
	authorization_servers    []string
	scopes_supported         []string
	bearer_methods_supported []string
	resource_documentation   string
}

// authorization_server_metadata_url returns the RFC 8414 well-known URL of an
// issuer. A path on the issuer is kept after the well-known segment.
pub fn authorization_server_metadata_url(issuer string) !string {
	return well_known_url(issuer, '/.well-known/oauth-authorization-server')
}

// openid_configuration_url returns the OpenID Connect discovery URL of an issuer.
pub fn openid_configuration_url(issuer string) !string {
	return well_known_url(issuer, '/.well-known/openid-configuration')
}

// protected_resource_metadata_url returns the RFC 9728 well-known URL of an
// MCP server resource. A path on the resource is kept after the well-known
// segment.
pub fn protected_resource_metadata_url(resource string) !string {
	return well_known_url(resource, '/.well-known/oauth-protected-resource')
}

fn well_known_url(base string, well_known_path string) !string {
	parsed := urllib.parse(base) or { return error('mcp.oauth: invalid URL `${base}`: ${err}') }
	if parsed.scheme == '' || parsed.host == '' {
		return error('mcp.oauth: `${base}` is not an absolute URL')
	}
	path := parsed.path.trim_right('/')
	return '${parsed.scheme}://${parsed.host}${well_known_path}${path}'
}

// fetch_authorization_server_metadata reads the RFC 8414 metadata of `issuer`,
// falling back to the OpenID Connect discovery document when the OAuth
// well-known endpoint does not answer.
pub fn fetch_authorization_server_metadata(issuer string) !AuthorizationServerMetadata {
	rfc8414_url := authorization_server_metadata_url(issuer)!
	response := http.get(rfc8414_url)!
	if response.status_code == 200 {
		return decode_metadata[AuthorizationServerMetadata](response.body, rfc8414_url)!
	}
	oidc_url := openid_configuration_url(issuer)!
	oidc_response := http.get(oidc_url)!
	if oidc_response.status_code != 200 {
		return error('mcp.oauth: no authorization server metadata at `${rfc8414_url}` (HTTP ${response.status_code}) or `${oidc_url}` (HTTP ${oidc_response.status_code})')
	}
	return decode_metadata[AuthorizationServerMetadata](oidc_response.body, oidc_url)!
}

// fetch_protected_resource_metadata reads the RFC 9728 metadata of an MCP
// server resource.
pub fn fetch_protected_resource_metadata(resource string) !ProtectedResourceMetadata {
	url := protected_resource_metadata_url(resource)!
	response := http.get(url)!
	if response.status_code != 200 {
		return error('mcp.oauth: no protected resource metadata at `${url}` (HTTP ${response.status_code})')
	}
	return decode_metadata[ProtectedResourceMetadata](response.body, url)!
}

fn decode_metadata[T](body string, url string) !T {
	return json.decode_standard[T](body.trim_space()) or {
		return error('mcp.oauth: malformed metadata at `${url}`: ${err}')
	}
}

// resource_metadata_url extracts the `resource_metadata` parameter of a
// WWW-Authenticate challenge (RFC 9728 section 5.1), or none when the
// challenge does not carry one.
pub fn resource_metadata_url(challenge string) ?string {
	needle := 'resource_metadata='
	position := challenge.to_lower().index(needle) or { return none }
	rest := challenge[position + needle.len..].trim_space()
	if rest.starts_with('"') {
		end := rest[1..].index('"') or { return none }
		return rest[1..1 + end]
	}
	mut end := rest.len
	for delimiter in [' ', ','] {
		if index := rest.index(delimiter) {
			if index < end {
				end = index
			}
		}
	}
	value := rest[..end].trim_space()
	if value == '' {
		return none
	}
	return value
}

// ClientAuthentication is one way of authenticating a token request: extra
// form fields, an Authorization header value, or both.
struct ClientAuthentication {
	header_value string
	fields       [][]string
}

// ClientAuthOptions collects what a client assertion or a secret needs.
struct ClientAuthOptions {
	client_id         string
	client_secret     string
	private_key_pem   string
	signing_alg       string
	key_id            string
	auth_method       string
	audience          string
	issuer            string
	subject           string
	include_client_id bool
}

fn client_authentication(options ClientAuthOptions) !ClientAuthentication {
	if options.private_key_pem != '' {
		assertion := sign_client_assertion(options)!
		mut fields := [
			['client_assertion_type', jwt_bearer_client_assertion_type],
			['client_assertion', assertion],
		]
		if options.include_client_id && options.client_id != '' {
			fields << ['client_id', options.client_id]
		}
		return ClientAuthentication{
			fields: fields
		}
	}
	if options.client_secret != '' && options.auth_method == client_secret_basic {
		credentials := base64.encode_str('${urllib.query_escape(options.client_id)}:${urllib.query_escape(options.client_secret)}')
		return ClientAuthentication{
			header_value: 'Basic ${credentials}'
		}
	}
	mut fields := [['client_id', options.client_id]]
	if options.client_secret != '' {
		fields << ['client_secret', options.client_secret]
	}
	return ClientAuthentication{
		fields: fields
	}
}

// ClientAssertionClaims is the JWT claim set of a private_key_jwt client
// assertion (RFC 7523 section 2.2).
struct ClientAssertionClaims {
	iss string
	sub string
	aud string
	exp i64
	iat i64
	jti string
}

fn sign_client_assertion(options ClientAuthOptions) !string {
	now := time.now().unix()
	claims := ClientAssertionClaims{
		iss: if options.issuer != '' { options.issuer } else { options.client_id }
		sub: if options.subject != '' { options.subject } else { options.client_id }
		aud: options.audience
		exp: now + 300
		iat: now
		jti: hex.encode(rand.bytes(16)!)
	}
	return sign_jwt(json.encode(claims), options.private_key_pem, options.signing_alg,
		options.key_id)
}

// JwtHeader is the protected header of the JWTs this module signs.
struct JwtHeader {
	alg string
	typ string = 'JWT'
	kid string @[omitempty]
}

// sign_jwt signs `payload` with the private key in `key_pem`. Only RS256
// (RSASSA-PKCS1-v1_5 with SHA-256) is implemented.
fn sign_jwt(payload string, key_pem string, alg string, kid string) !string {
	if alg != 'RS256' {
		return error('mcp.jwt: signing algorithm `${alg}` is not supported; only RS256 is implemented')
	}
	header := JwtHeader{
		alg: alg
		kid: kid
	}
	signing_input := '${base64.url_encode_str(json.encode(header))}.${base64.url_encode_str(payload)}'
	private_key := rsa.PrivateKey.from_pem(key_pem) or {
		return error('mcp.jwt: could not read the RSA private key: ${err}')
	}
	digest := sha256.sum(signing_input.bytes())
	signature := private_key.sign_pkcs1v15(.sha256, digest) or {
		return error('mcp.jwt: could not sign the JWT: ${err}')
	}
	return '${signing_input}.${base64.url_encode(signature)}'
}

// jwt_payload decodes the payload segment of a compact JWT.
fn jwt_payload(token string) !string {
	parts := token.trim_space().split('.')
	if parts.len != 3 {
		return error('mcp.jwt: expected a compact JWT with three segments')
	}
	return base64.url_decode_str(parts[1])
}

// post_token_request posts a token request and decodes its response.
fn post_token_request(
	endpoint string,
	fields [][]string,
	authentication ClientAuthentication,
	expected_issuer string
) !OAuthTokenResponse {
	mut header := http.new_header(key: .content_type, value: 'application/x-www-form-urlencoded')
	if authentication.header_value != '' {
		header.set(.authorization, authentication.header_value)
	}
	mut request_fields := fields.clone()
	request_fields << authentication.fields
	response := http.fetch(
		method: .post
		url:    endpoint
		data:   encode_form(request_fields)
		header: header
	)!
	if response.status_code != 200 {
		return error(token_endpoint_error(response))
	}
	return parse_token_response(response.body, expected_issuer)
}

fn token_endpoint_error(response http.Response) string {
	oauth_error := json.decode_standard[OAuthError](response.body.trim_space()) or {
		return 'mcp.oauth: token endpoint returned HTTP ${response.status_code}'
	}
	detail := if oauth_error.error_description != '' {
		'${oauth_error.error}: ${oauth_error.error_description}'
	} else {
		oauth_error.error
	}
	return 'mcp.oauth: token endpoint returned HTTP ${response.status_code}: ${detail}'
}

// encode_form encodes fields as application/x-www-form-urlencoded data, in
// order, skipping empty values.
fn encode_form(fields [][]string) string {
	mut parts := []string{cap: fields.len}
	for field in fields {
		if field.len != 2 || field[1] == '' {
			continue
		}
		parts << '${urllib.query_escape(field[0])}=${urllib.query_escape(field[1])}'
	}
	return parts.join('&')
}
