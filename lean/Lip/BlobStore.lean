import Lip.Model
import HaclStar.Hex
import HaclStar.Hmac
import HaclStar.Sha256
import HttpLean.Encoding
import HttpLean.Types
import HttpLean.Url
import Std.Time

namespace Lip

open System

/-- Minimal attachment blob storage interface supporting hardened local filesystem
storage and optional S3-compatible HTTPS object storage. -/
structure BlobStore where
  put : String → String → ByteArray → IO Unit
  get : String → IO (Option ByteArray)
  delete : String → IO Unit

namespace BlobStore

def isSafeKey (key : String) : Bool :=
  !key.isEmpty && key.length ≤ 255 && key != "." && key != ".." &&
    !key.startsWith "." &&
    key.toList.all fun c =>
      c != '/' && c != '\\' && c != '\x00' && c.toNat ≥ 33 && c.toNat < 127

/-- Check whether `candidate` resolves inside `root` (prevents symlink escape). -/
def isWithinRoot (root candidate : FilePath) : Bool :=
  let rootStr := root.toString
  let candStr := candidate.toString
  if rootStr == "/" then candStr.startsWith "/"
  else
    let normalizedRoot := if rootStr.endsWith "/" then (rootStr.dropEnd 1).toString else rootStr
    candStr == normalizedRoot || candStr.startsWith (normalizedRoot ++ "/")

/-- Hardened local filesystem blob store: enforces strict key validation, `0700`
directory mode, atomic temp-file + `0600` + rename writes, and `realPath` root containment. -/
def localFs (root : FilePath) : BlobStore := {
  put := fun key _ bytes => do
    unless isSafeKey key do throw (IO.userError "Invalid attachment storage key")
    IO.FS.createDirAll root
    IO.setAccessRights root { user := { read := true, write := true, execution := true } }
    let realRoot ← IO.FS.realPath root
    let suffix ← randomToken 8
    let tmpPath := realRoot / s!".tmp-{key}-{suffix}"
    let finalPath := realRoot / key
    try
      IO.FS.writeBinFile tmpPath bytes
      IO.setAccessRights tmpPath { user := { read := true, write := true } }
      IO.FS.rename tmpPath finalPath
    catch err =>
      let _ ← (IO.FS.removeFile tmpPath).toBaseIO
      throw err
  get := fun key => do
    unless isSafeKey key do return none
    if !(← root.pathExists) then return none
    let realRoot ← IO.FS.realPath root
    let target := realRoot / key
    if !(← target.pathExists) then return none
    let realTarget ← IO.FS.realPath target
    unless isWithinRoot realRoot realTarget do return none
    unless (← realTarget.metadata).type == .file do return none
    return some (← IO.FS.readBinFile realTarget)
  delete := fun key => do
    unless isSafeKey key do return
    if !(← root.pathExists) then return
    let realRoot ← IO.FS.realPath root
    let target := realRoot / key
    if !(← target.pathExists) then return
    let realTarget ← IO.FS.realPath target
    unless isWithinRoot realRoot realTarget do return
    let _ ← (IO.FS.removeFile realTarget).toBaseIO
}

structure S3Config where
  endpoint : String
  bucket : String
  region : String := "us-east-1"
  accessKeyId : String
  secretAccessKey : String
  keyPrefix : String := ""
  pathStyle : Bool := true

private def utcDateTimeStrings : IO (String × String) := do
  let ts ← Std.Time.Timestamp.now
  let dt := Std.Time.DateTime.ofTimestampWithZone ts Std.Time.TimeZone.UTC
  let iso := dt.toISO8601String
  -- Format "YYYY-MM-DDTHH:MM:SS..." -> ("YYYYMMDD", "YYYYMMDDTHHMMSSZ")
  let compact := ((iso.replace "-" "").replace ":" "").take 15 |>.toString
  let dateStamp := (compact.take 8).toString
  let amzDate := compact ++ "Z"
  return (dateStamp, amzDate)

private def sha256Hex (bytes : ByteArray) : String :=
  HaclStar.Hex.encode (HaclStar.sha256 bytes)

private def encodeS3Path (path : String) : String :=
  let parts := path.splitOn "/"
  String.intercalate "/" (parts.map HttpLean.Encoding.encodeComponent)

/-- Compute AWS Signature Version 4 headers (`host`, `x-amz-date`, `x-amz-content-sha256`,
`authorization`, and optional `content-type`) for an S3-compatible object request. -/
def signV4 (cfg : S3Config) (method host canonicalPath : String) (payload : ByteArray)
    (dateStamp amzDate : String) (contentType? : Option String := none) : HttpLean.Headers :=
  let payloadHash := sha256Hex payload
  let baseHeaders : Array (String × String) := #[
    ("host", host),
    ("x-amz-content-sha256", payloadHash),
    ("x-amz-date", amzDate)
  ]
  let signedPairs := match contentType? with
    | some ct => (#[("content-type", ct)] ++ baseHeaders).qsort (·.1 < ·.1)
    | none => baseHeaders.qsort (·.1 < ·.1)
  let canonicalHeaders := String.join (signedPairs.toList.map fun (k, v) => s!"{k}:{v}\n")
  let signedHeaders := String.intercalate ";" (signedPairs.toList.map Prod.fst)
  let canonicalRequest :=
    s!"{method}\n{encodeS3Path canonicalPath}\n\n{canonicalHeaders}\n{signedHeaders}\n{payloadHash}"
  let credentialScope := s!"{dateStamp}/{cfg.region}/s3/aws4_request"
  let stringToSign :=
    s!"AWS4-HMAC-SHA256\n{amzDate}\n{credentialScope}\n{sha256Hex canonicalRequest.toUTF8}"
  let kDate := HaclStar.hmacSha256 ("AWS4" ++ cfg.secretAccessKey).toUTF8 dateStamp.toUTF8
  let kRegion := HaclStar.hmacSha256 kDate cfg.region.toUTF8
  let kService := HaclStar.hmacSha256 kRegion "s3".toUTF8
  let kSigning := HaclStar.hmacSha256 kService "aws4_request".toUTF8
  let signature := HaclStar.Hex.encode (HaclStar.hmacSha256 kSigning stringToSign.toUTF8)
  let auth :=
    s!"AWS4-HMAC-SHA256 Credential={cfg.accessKeyId}/{credentialScope}, SignedHeaders={signedHeaders}, Signature={signature}"
  let out := #[
    ("x-amz-date", amzDate),
    ("x-amz-content-sha256", payloadHash),
    ("authorization", auth)
  ]
  match contentType? with
  | some ct => out.push ("content-type", ct)
  | none => out

private def s3Target (cfg : S3Config) (key : String) : Except String (String × String × String) := do
  let trimmed := if cfg.endpoint.endsWith "/" then (cfg.endpoint.dropEnd 1).toString else cfg.endpoint
  let uri ← (HttpLean.Url.parseInitial trimmed).mapError fun _ => "Invalid S3 endpoint URL"
  let baseHost := match uri.host with
    | .name n => toString n
    | .ipv4 ip => toString ip
    | .ipv6 ip => s!"[{ip}]"
  let hostWithPort := match uri.explicitPort with
    | some port => s!"{baseHost}:{port}"
    | none => baseHost
  let objKey := if cfg.keyPrefix.isEmpty then key else s!"{cfg.keyPrefix}/{key}"
  if cfg.pathStyle then
    let path := s!"/{cfg.bucket}/{objKey}"
    return (hostWithPort, path, trimmed ++ encodeS3Path path)
  else
    let scheme := match uri.scheme with | .https => "https" | .http => "http"
    let vhost := s!"{cfg.bucket}.{hostWithPort}"
    let path := s!"/{objKey}"
    return (vhost, path, s!"{scheme}://{vhost}" ++ encodeS3Path path)

/-- Optional S3-compatible HTTPS blob store backed by `HttpLean.Client` + HACL* SigV4. -/
def s3 (http : HttpLean.Client) (cfg : S3Config) : BlobStore := {
  put := fun key contentType bytes => do
    unless isSafeKey key do throw (IO.userError "Invalid attachment storage key")
    let (host, path, url) ← IO.ofExcept ((s3Target cfg key).mapError IO.userError)
    let (dateStamp, amzDate) ← utcDateTimeStrings
    let headers := signV4 cfg "PUT" host path bytes dateStamp amzDate (some contentType)
    match ← http.send { method := "PUT", url, headers, body := bytes } with
    | .ok resp =>
      unless resp.status >= 200 && resp.status < 300 do
        throw (IO.userError s!"S3 PUT failed with status {resp.status}")
    | .error err => throw (IO.userError s!"S3 PUT transport error: {err}")
  get := fun key => do
    unless isSafeKey key do return none
    let (host, path, url) ← IO.ofExcept ((s3Target cfg key).mapError IO.userError)
    let (dateStamp, amzDate) ← utcDateTimeStrings
    let headers := signV4 cfg "GET" host path ByteArray.empty dateStamp amzDate
    match ← http.send { method := "GET", url, headers } with
    | .ok resp =>
      if resp.status == 200 then return some resp.body
      else if resp.status == 404 then return none
      else throw (IO.userError s!"S3 GET failed with status {resp.status}")
    | .error err => throw (IO.userError s!"S3 GET transport error: {err}")
  delete := fun key => do
    unless isSafeKey key do return
    let (host, path, url) ← IO.ofExcept ((s3Target cfg key).mapError IO.userError)
    let (dateStamp, amzDate) ← utcDateTimeStrings
    let headers := signV4 cfg "DELETE" host path ByteArray.empty dateStamp amzDate
    let _ ← http.send { method := "DELETE", url, headers }
}

end BlobStore
end Lip
