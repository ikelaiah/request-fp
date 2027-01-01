unit Request;

{$mode objfpc}{$H+}{$J-}
{$ModeSwitch advancedrecords}

interface

uses
  Classes, SysUtils, fphttpclient, opensslsockets, openssl,
  HTTPDefs, sockets, fpjson, jsonparser, jsonscanner,
  httpprotocol, URIParser, Request.TLS, Request.Digest
  {$IFDEF UNIX}, BaseUnix{$ENDIF}
  {$IFDEF WINDOWS}, Windows{$ENDIF};

const
  REQUEST_FP_VERSION = '1.6.0';
  DEFAULT_USER_AGENT = 'Request-FP/' + REQUEST_FP_VERSION;
  { Retries for GET, HEAD, PUT, and DELETE: count and first delay. }
  DEFAULT_RETRY_COUNT = 2;
  DEFAULT_RETRY_DELAY_MS = 250;
  DEFAULT_MAX_REDIRECTS = 16;
  DEFAULT_CHUNK_SIZE = 8192;
  DEFAULT_MAX_LINE_BYTES = 1024 * 1024;
  {$IFDEF DEBUG}
    DEBUG_MODE = True;
  {$ELSE}
    DEBUG_MODE = False;
  {$ENDIF}

type
  { Base class for every error raised by Request-FP. }
  ERequestError = class(Exception);
  { Connection, DNS, socket, or TLS transport failure. }
  ENetworkError = class(ERequestError);
  { Connect timeout, or a read/write failure after the I/O timeout elapsed. }
  ETimeoutError = class(ENetworkError);
  { Server verification or local client identity failure. Never retried. }
  ECertificateError = class(ENetworkError);
  { Invalid proxy settings or a refused or malformed CONNECT response. }
  EProxyError = class(ERequestError);
  { Invalid or incomplete compressed response. Never retried. }
  EContentDecodingError = class(ERequestError);
  { Following the next Location would exceed the configured limit. }
  ETooManyRedirects = class(ERequestError);

  { Progress counts decoded bytes. Total is -1 for compressed responses
    or when the server sends no Content-Length. Raise an exception to cancel. }
  TProgressProc = procedure(Received, Total: Int64);
  TProgressEvent = procedure(Received, Total: Int64) of object;

  { Return True to continue reading, False to stop the transfer. }
  TChunkFunc = function(const Chunk: TBytes): Boolean;
  TChunkEvent = function(const Chunk: TBytes): Boolean of object;
  TLineFunc = function(const Line: string): Boolean;
  TLineEvent = function(const Line: string): Boolean of object;

  { TKeyValue - Simple key-value pair }
  TKeyValue = record
    Key: string;
    Value: string;
  private
    FDigestUser, FDigestPassword: string;
  public
    { Helper constructor for creating key-value pairs }
    class function Create(const AKey, AValue: string): TKeyValue; static;
  end;

  { A reusable snapshot of the initial request. Copies can be edited independently. }
  TPreparedRequest = record
  private
    FMethod, FURL, FBody: string;
    FHasBody: Boolean;
    FHeaders: array of TKeyValue;
    FDigest: TDigestAuth;
    function HeaderIndex(const Name: string): Integer;
    procedure SetMethod(const Value: string);
    procedure SetURL(const Value: string);
    procedure SetBodyBytes(const Value: string);
  public
    property Method: string read FMethod write SetMethod;
    property URL: string read FURL write SetURL;
    property Body: string read FBody write SetBodyBytes;
    property HasBody: Boolean read FHasBody;
    { Body alone preserves Content-Type. ClearBody removes both. }
    procedure SetBody(const Data, ContentType: string);
    procedure ClearBody;
    function HeaderNames: TStringArray;
    function HeaderValue(const Name: string): string;
    procedure SetHeader(const Name, Value: string);
    procedure RemoveHeader(const Name: string);
  end;

  { One followed redirect. Location is the server's value, NextURL is
    the absolute destination. Intermediate bodies are not retained. }
  TRedirect = record
    Method, URL: string;
    StatusCode: Integer;
    Location, NextURL: string;
  end;
  TRedirectHistory = array of TRedirect;

  { Response record with automatic memory management }
  TResponse = record
  private
    FContent: string;
    FHeaders: string;
    FEncoding, FText: string;
    FUnsupportedCoding: Boolean;
    FJSON: TJSONData;
    procedure ResetDecoding;
    function GetEncoding: string;
    procedure SetEncoding(const Value: string);
    function GetText: string;
    function GetOK: Boolean;
    
    function GetJSON: TJSONData;
  public
    StatusCode: Integer;
    { True if an IterContent or IterLines callback requested an early stop. }
    Stopped: Boolean;
    { URL that returned this response and redirects followed to reach it. }
    URL: string;
    History: TRedirectHistory;
    { A redirect status with a non-empty Location header. }
    function IsRedirect: Boolean;
    
    { Source charset for Text and JSON. Assign '' to detect it again.
      Changing it invalidates any borrowed JSON value. }
    property Encoding: string read GetEncoding write SetEncoding;
    { Decoded UTF-8 text. Use Bytes for the original body after decompression. }
    property Text: string read GetText;
    { Parsed on first access. Empty bodies return nil. Parse failures raise
      ERequestError. The response owns the value and all its children. }
    property JSON: TJSONData read GetJSON;
    { Returns False and sets Value to nil for an empty or unparseable body.
      On success Value borrows the same object as JSON, including JSON null. }
    function TryJSON(out Value: TJSONData): Boolean;
    { True when the response status is in the 200..299 range. }
    property OK: Boolean read GetOK;

    // Returns the value of a response header (case-insensitive), or empty string if not found
    function HeaderValue(const Name: string): string;
    // Returns every value of a header in order (for example several Set-Cookie)
    function HeaderValues(const Name: string): TStringArray;
    // Returns the response header names in order, without duplicates
    function HeaderNames: TStringArray;
    // Sets raw header text captured from the HTTP client (for use by session API)
    procedure SetHeadersText(const AHeaders: string);
    // True if status is within 200..299
    function IsSuccessStatus: Boolean;
    // Raises ERequestError when status is outside 200..299
    procedure RaiseForStatus;
    // Saves the response body bytes to a file unchanged (safe for binary data)
    procedure SaveToFile(const FilePath: string);
    // Writes the response body bytes to Stream unchanged
    procedure SaveToStream(Stream: TStream);
    // Returns a copy of the response body as raw bytes
    function Bytes: TBytes;
    
    { Helper method to set the response content and JSON data }
    procedure SetContent(const AContent: string; AJSON: TJSONData = nil);
    
    { Management operators for automatic initialization/cleanup }
    
    {
      @description Initializes a TResponse record with default values
      
      @usage Called automatically when a TResponse is created:
             - When a variable of this type is declared
             - When memory for this type is allocated
             - When this type is used as a field in another record
      
      @warning No need to call this manually; Free Pascal handles this automatically
    }
    class operator Initialize(var Response: TResponse);
    
    {
      @description Finalizes a TResponse record, releasing resources
      
      @usage Called automatically when:
             - A variable goes out of scope
             - Memory for this type is freed
             - The containing record is finalized
      
      @warning No need to call this manually; Free Pascal handles this automatically
    }
    class operator Finalize(var Response: TResponse);
    
    {
      @description Copies a TResponse record, performing a deep copy of fields
      
      @usage Called automatically when:
             - A TResponse is assigned to another TResponse
             - A TResponse is passed by value to a function or method
      
      @warning No need to call this manually; Free Pascal handles this automatically
    }
    class operator Copy(constref Source: TResponse; var Dest: TResponse);
  end;
  
  {
    @description Structured result type that includes both success/error info and the response
    
    @usage Use for error handling when making HTTP requests where you want to handle
           potential failures gracefully without exceptions
  }
  TRequestResult = record
  private
    function GetOK: Boolean;
  public
    Success: Boolean;
    Response: TResponse;  // Will be automatically initialized and finalized
    Error: string;
    { True only when transport succeeded and the response status is 2xx. }
    property OK: Boolean read GetOK;
  end;

  { Writes a download to a unique sibling file. Commit replaces FilePath with it;
    freeing without Commit deletes the partial file, so FilePath is never left
    half-written. Used by Download; applications rarely need it directly. }
  TDownloadFile = class
  private
    FFilePath: string;
    FPartPath: string;
    FStream: TFileStream;
    FCommitted: Boolean;
  public
    { Raises ERequestError if the partial file cannot be created. }
    constructor Create(const AFilePath: string);
    destructor Destroy; override;
    { Replaces FilePath with the partial file. Raises ERequestError on failure. }
    procedure Commit;
    property Stream: TFileStream read FStream;
  end;

  { Write-only adapter shared by Http and THttpSession. Use IterContent
    or IterLines to have the request manage its lifetime. }
  TBodyIterator = class(TStream)
  private
    FChunkFunc: TChunkFunc;
    FChunkEvent: TChunkEvent;
    FLineFunc: TLineFunc;
    FLineEvent: TLineEvent;
    FLimit: Integer;
    FPending: TMemoryStream;
    FSkipLF: Boolean;
    procedure WriteChunks(Data: PByte; Count: Integer);
    procedure WriteLines(Data: PByte; Count: Integer);
    procedure Append(Data: PByte; Count: Integer);
    procedure EmitLine;
    procedure Finish;
  public
    constructor CreateChunks(SizeLimit: Integer; Func: TChunkFunc; Event: TChunkEvent);
    constructor CreateLines(SizeLimit: Integer; Func: TLineFunc; Event: TLineEvent);
    destructor Destroy; override;
    function Read(var Buffer; Count: LongInt): LongInt; override;
    function Write(const Buffer; Count: LongInt): LongInt; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

  { Global HTTP functions }
  THttp = record
    { Build an editable request without opening a connection. }
    class function Prepare(const Method, URL: string; const Body: string = '';
      const ContentType: string = 'application/x-www-form-urlencoded'): TPreparedRequest; static; overload;
    class function Prepare(const Method, URL: string;
      const Headers: array of TKeyValue): TPreparedRequest; static; overload;
    class function Prepare(const Method, URL: string;
      const Headers, Params: array of TKeyValue): TPreparedRequest; static; overload;
    class function Prepare(const Method, URL, Body, ContentType: string;
      const Headers, Params: array of TKeyValue): TPreparedRequest; static; overload;
    { Send the snapshot using current transport settings. }
    class function Send(const Prepared: TPreparedRequest): TResponse; static; overload;
    class function Send(const Prepared: TPreparedRequest; AllowRedirects: Boolean): TResponse; static; overload;
    class function TrySend(const Prepared: TPreparedRequest): TRequestResult; static; overload;
    class function TrySend(const Prepared: TPreparedRequest; AllowRedirects: Boolean): TRequestResult; static; overload;

    {
      @description Performs a simple HTTP GET request
      
      @usage Use for quick GET requests without needing to configure options
      
      @param URL The URL to send the GET request to
      
      @returns TResponse containing the result of the HTTP request
      
      @warning May raise ERequestError for network or protocol errors
      
      @example
        var
          Response: TResponse;
        begin
          Response := THttp.Get('https://api.example.com/users');
          // Or using the global constant:
          Response := Http.Get('https://api.example.com/users');
          
          WriteLn('Status: ', Response.StatusCode);
          WriteLn('Body: ', Response.Text);
        end;
    }
    class function Get(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;
    
    {
      @description Performs a simple HTTP POST request
      
      @usage Use for quick POST requests without needing to configure many options
      
      @param URL The URL to send the POST request to
      @param Data Optional form data to include in the request body
      
      @returns TResponse containing the result of the HTTP request
      
      @warning May raise ERequestError for network or protocol errors.
               Sets Content-Type to application/x-www-form-urlencoded if Data is provided.
      
      @example
        var
          Response: TResponse;
        begin
          Response := THttp.Post('https://api.example.com/users', 'name=John&age=30');
          // Or using the global constant:
          Response := Http.Post('https://api.example.com/users', 'name=John&age=30');
          
          WriteLn('Status: ', Response.StatusCode);
        end;
    }
    class function Post(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;
    
    {
      @description Performs a simple HTTP PUT request
      
      @usage Use for quick PUT requests without needing to configure many options
      
      @param URL The URL to send the PUT request to
      @param Data Optional form data to include in the request body
      
      @returns TResponse containing the result of the HTTP request
      
      @warning May raise ERequestError for network or protocol errors.
               Sets Content-Type to application/x-www-form-urlencoded if Data is provided.
      
      @example
        var
          Response: TResponse;
        begin
          Response := THttp.Put('https://api.example.com/users/1', 'name=John&age=30');
          // Or using the global constant:
          Response := Http.Put('https://api.example.com/users/1', 'name=John&age=30');
          
          WriteLn('Status: ', Response.StatusCode);
        end;
    }
    class function Put(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;
    
    {
      @description Performs a simple HTTP DELETE request
      
      @usage Use for quick DELETE requests without needing to configure options
      
      @param URL The URL to send the DELETE request to
      
      @returns TResponse containing the result of the HTTP request
      
      @warning May raise ERequestError for network or protocol errors
      
      @example
        var
          Response: TResponse;
        begin
          Response := THttp.Delete('https://api.example.com/users/1');
          // Or using the global constant:
          Response := Http.Delete('https://api.example.com/users/1');
          
          WriteLn('Status: ', Response.StatusCode);
        end;
    }
    class function Delete(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;

    (*
      @description Performs a simple HTTP POST request with JSON data
      
      @usage Use for quick POST requests with JSON data without configuring many options
      
      @param URL The URL to send the POST request to
      @param JSON The JSON string to send in the request body
      
      @returns TResponse containing the result of the HTTP request
      
      @warning May raise ERequestError for network or protocol errors.
               Automatically sets Content-Type to application/json.
      
      @example
        var
          Response: TResponse;
          JSON: string;
        begin
          JSON := '{"name":"John","age":30}';
          Response := THttp.PostJSON('https://api.example.com/users', JSON);
          // Or using the global constant:
          Response := Http.PostJSON('https://api.example.com/users', JSON);
          
          WriteLn('Status: ', Response.StatusCode);
        end;
    *)
    class function PostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;
    class function PostJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static; overload;

    { Encodes Fields as application/x-www-form-urlencoded and posts them. }
    class function PostForm(const URL: string; const Fields: array of TKeyValue; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;
    
    {
      @description Performs a HTTP GET request with error handling
      
      @usage Use when you want to handle errors without exceptions
      
      @param URL The URL to send the GET request to
      
      @returns TRequestResult containing success flag, response, and error message
      
      @warning Never raises exceptions, even for network errors. Check the Success
               flag and Error string to handle failures.
      
      @example
        var
          Result: TRequestResult;
        begin
          Result := THttp.TryGet('https://api.example.com/users');
          // Or using the global constant:
          Result := Http.TryGet('https://api.example.com/users');
          
          if Result.Success then
            WriteLn('Success: ', Result.Response.Text)
          else
            WriteLn('Error: ', Result.Error);
        end;
    }
    class function TryGet(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static;
    
    {
      @description Performs a HTTP POST request with error handling
      
      @usage Use when you want to handle errors without exceptions
      
      @param URL The URL to send the POST request to
      @param Data Optional form data to include in the request body
      
      @returns TRequestResult containing success flag, response, and error message
      
      @warning Never raises exceptions, even for network errors. Check the Success
               flag and Error string to handle failures.
      
      @example
        var
          Result: TRequestResult;
        begin
          Result := THttp.TryPost('https://api.example.com/users', 'name=John&age=30');
          // Or using the global constant:
          Result := Http.TryPost('https://api.example.com/users', 'name=John&age=30');
          
          if Result.Success then
            WriteLn('Success: ', Result.Response.StatusCode)
          else
            WriteLn('Error: ', Result.Error);
        end;
    }
    class function TryPost(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static;
    class function TryPostForm(const URL: string; const Fields: array of TKeyValue; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static;
    class function TryPostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static; overload;
    class function TryPostJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static; overload;
    {
      @description Performs a HTTP PUT request with error handling
    }
    class function TryPut(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static;
    {
      @description Performs a HTTP DELETE request with error handling
    }
    class function TryDelete(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static;
    
    {
      @description Performs a simple HTTP POST request with multipart/form-data
      
      @usage Use for quick POST requests with file uploads without configuring many options
      
      @param URL The URL to send the POST request to
      @param Fields Optional form fields to include in the request
      @param Files Optional files to upload
      
      @returns TResponse containing the result of the HTTP request
      
      @warning May raise ERequestError for network or protocol errors.
               Automatically sets Content-Type to multipart/form-data.
      
      @example
        var
          Response: TResponse;
        begin
          Response := THttp.PostMultipart('https://api.example.com/upload',
                                         ['field1=value1', 'field2=value2'],
                                         ['file1=/path/to/file1', 'file2=/path/to/file2']);
          // Or using the global constant:
          Response := Http.PostMultipart('https://api.example.com/upload',
                                         ['field1=value1', 'field2=value2'],
                                         ['file1=/path/to/file1', 'file2=/path/to/file2']);
          
          WriteLn('Status: ', Response.StatusCode);
        end;
    }
    class function PostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static;
    
    // Ergonomic overloads for procedural API
    class function Get(const URL: string): TResponse; static; overload;
    { Override redirect following for this call only. }
    class function Get(const URL: string; AllowRedirects: Boolean): TResponse; static; overload;
    class function Get(const URL: string; const Headers, Params: array of TKeyValue;
      AllowRedirects: Boolean): TResponse; static; overload;
    class function Get(const URL: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function GetWithParams(const URL: string; const Params: array of TKeyValue): TResponse; static;
    class function Post(const URL: string; const Data: string): TResponse; static; overload;
    class function Post(const URL: string; const Data: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function PostForm(const URL: string; const Fields: array of TKeyValue): TResponse; static; overload;
    class function PostForm(const URL: string; const Fields: array of TKeyValue; const Headers: array of TKeyValue): TResponse; static; overload;
    class function Put(const URL: string; const Data: string): TResponse; static; overload;
    class function Put(const URL: string; const Data: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function Delete(const URL: string): TResponse; static; overload;
    class function Delete(const URL: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function PostJSON(const URL: string; const JSON: string): TResponse; static; overload;
    class function PostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function PostJSON(const URL: string; const JSON: TJSONData): TResponse; static; overload;
    class function PostJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TResponse; static; overload;
    // Ergonomic overloads for TryGet and TryPost
    class function TryGet(const URL: string): TRequestResult; static; overload;
    class function TryGet(const URL: string; AllowRedirects: Boolean): TRequestResult; static; overload;
    class function TryGet(const URL: string; const Headers, Params: array of TKeyValue;
      AllowRedirects: Boolean): TRequestResult; static; overload;
    class function TryGet(const URL: string; const Headers: array of TKeyValue): TRequestResult; static; overload;
    class function TryGetWithParams(const URL: string; const Params: array of TKeyValue): TRequestResult; static;
    class function TryPost(const URL: string; const Data: string): TRequestResult; static; overload;
    class function TryPost(const URL: string; const Data: string; const Headers: array of TKeyValue): TRequestResult; static; overload;
    class function TryPostForm(const URL: string; const Fields: array of TKeyValue): TRequestResult; static; overload;
    class function TryPostForm(const URL: string; const Fields: array of TKeyValue; const Headers: array of TKeyValue): TRequestResult; static; overload;
    class function TryPostJSON(const URL: string; const JSON: string): TRequestResult; static; overload;
    class function TryPostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TRequestResult; static; overload;
    class function TryPostJSON(const URL: string; const JSON: TJSONData): TRequestResult; static; overload;
    class function TryPostJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TRequestResult; static; overload;
    class function TryPut(const URL: string; const Data: string): TRequestResult; static; overload;
    class function TryPut(const URL: string; const Data: string; const Headers: array of TKeyValue): TRequestResult; static; overload;
    class function TryDelete(const URL: string): TRequestResult; static; overload;
    class function TryDelete(const URL: string; const Headers: array of TKeyValue): TRequestResult; static; overload;
    // TryPostMultipart variants
    class function TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static;
    // Ergonomic overloads for PostMultipart
    class function PostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TResponse; static; overload;
    class function PostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue): TResponse; static; overload;
    // Ergonomic overloads for TryPostMultipart
    class function TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TRequestResult; static; overload;
    class function TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue): TRequestResult; static; overload;

    { PUT and PATCH a JSON string or TJSONData value with
      Content-Type: application/json (a Content-Type in Headers wins). }
    class function PutJSON(const URL: string; const JSON: string): TResponse; static; overload;
    class function PutJSON(const URL: string; const JSON: TJSONData): TResponse; static; overload;
    class function PutJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function PutJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TResponse; static; overload;
    class function PatchJSON(const URL: string; const JSON: string): TResponse; static; overload;
    class function PatchJSON(const URL: string; const JSON: TJSONData): TResponse; static; overload;
    class function PatchJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function PatchJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TResponse; static; overload;
    class function TryPutJSON(const URL: string; const JSON: string): TRequestResult; static; overload;
    class function TryPutJSON(const URL: string; const JSON: TJSONData): TRequestResult; static; overload;
    class function TryPatchJSON(const URL: string; const JSON: string): TRequestResult; static; overload;
    class function TryPatchJSON(const URL: string; const JSON: TJSONData): TRequestResult; static; overload;

    { PATCH sends Data like Put. }
    class function Patch(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static; overload;
    class function Patch(const URL: string; const Data: string): TResponse; static; overload;
    class function Patch(const URL: string; const Data: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function TryPatch(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static; overload;
    class function TryPatch(const URL: string; const Data: string): TRequestResult; static; overload;
    class function TryPatch(const URL: string; const Data: string; const Headers: array of TKeyValue): TRequestResult; static; overload;

    { HEAD returns status and headers only; Text is empty. }
    class function Head(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse; static; overload;
    class function Head(const URL: string): TResponse; static; overload;
    class function Head(const URL: string; const Headers: array of TKeyValue): TResponse; static; overload;
    class function TryHead(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult; static; overload;
    class function TryHead(const URL: string): TRequestResult; static; overload;
    class function TryHead(const URL: string; const Headers: array of TKeyValue): TRequestResult; static; overload;

    { Streams a GET response to FilePath without holding it in memory.
      A 2xx body goes to a unique .part file, which replaces FilePath once
      complete; Response.Text is then empty. Any other status leaves FilePath
      untouched and puts the body in Response.Text. A failed or cancelled
      transfer deletes the partial file. }
    class function Download(const URL, FilePath: string): TResponse; static; overload;
    class function Download(const URL, FilePath: string; OnProgress: TProgressProc): TResponse; static; overload;
    class function Download(const URL, FilePath: string; OnProgress: TProgressEvent): TResponse; static; overload;
    class function Download(const URL, FilePath: string; const Headers, Params: array of TKeyValue): TResponse; static; overload;
    class function Download(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TResponse; static; overload;
    class function Download(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TResponse; static; overload;
    class function TryDownload(const URL, FilePath: string): TRequestResult; static; overload;
    class function TryDownload(const URL, FilePath: string; OnProgress: TProgressProc): TRequestResult; static; overload;
    class function TryDownload(const URL, FilePath: string; OnProgress: TProgressEvent): TRequestResult; static; overload;
    class function TryDownload(const URL, FilePath: string; const Headers, Params: array of TKeyValue): TRequestResult; static; overload;
    class function TryDownload(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TRequestResult; static; overload;
    class function TryDownload(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TRequestResult; static; overload;

    { Visit nonempty chunks of up to ChunkSize bytes as a 2xx GET arrives.
      Return False to stop. Non-2xx bodies remain available in Response.Text. }
    class function IterContent(const URL: string; OnChunk: TChunkFunc;
      ChunkSize: Integer = DEFAULT_CHUNK_SIZE): TResponse; static; overload;
    class function IterContent(const URL: string; OnChunk: TChunkEvent;
      ChunkSize: Integer = DEFAULT_CHUNK_SIZE): TResponse; static; overload;
    { Visit byte strings without CR, LF or CRLF. Keeps blank lines and a
      final unterminated line. MaxLineBytes excludes the line ending. }
    class function IterLines(const URL: string; OnLine: TLineFunc;
      MaxLineBytes: Integer = DEFAULT_MAX_LINE_BYTES): TResponse; static; overload;
    class function IterLines(const URL: string; OnLine: TLineEvent;
      MaxLineBytes: Integer = DEFAULT_MAX_LINE_BYTES): TResponse; static; overload;

    { Streams a GET response into Stream (written at its current position).
      Same rules as Download: only a 2xx body is written to Stream; any other
      body is returned in Response.Text. Bytes already written stay in Stream
      if the transfer fails. The caller owns Stream. }
    class function GetToStream(const URL: string; Stream: TStream): TResponse; static; overload;
    class function GetToStream(const URL: string; Stream: TStream; OnProgress: TProgressProc): TResponse; static; overload;
    class function GetToStream(const URL: string; Stream: TStream; OnProgress: TProgressEvent): TResponse; static; overload;
    class function GetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue): TResponse; static; overload;
    class function GetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TResponse; static; overload;
    class function GetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TResponse; static; overload;
    class function TryGetToStream(const URL: string; Stream: TStream): TRequestResult; static; overload;
    class function TryGetToStream(const URL: string; Stream: TStream; OnProgress: TProgressProc): TRequestResult; static; overload;
    class function TryGetToStream(const URL: string; Stream: TStream; OnProgress: TProgressEvent): TRequestResult; static; overload;
    class function TryGetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue): TRequestResult; static; overload;
    class function TryGetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TRequestResult; static; overload;
    class function TryGetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TRequestResult; static; overload;

    { I/O timeout in milliseconds for all Http requests (default 30000).
      0 waits forever. Sessions have their own SetTimeout. }
    class procedure SetTimeout(Milliseconds: Integer); static;
    class function GetTimeout: Integer; static;

    { Use a PEM CA file instead of system trust for stateless calls.
      An empty path restores the platform default. }
    class procedure SetCABundle(const FilePath: string); static;
    class function GetCABundle: string; static;
    { Client identity for stateless HTTPS requests. Omit KeyFile for a
      combined PEM. Use SetClientCertificate('') to clear the identity. }
    class procedure SetClientCertificate(const CertificateFile: string;
      const KeyFile: string = ''); static;

    { Follow up to 16 redirects by default. False returns the original 3xx.
      With following enabled, exceeding MaxRedirects raises ETooManyRedirects. }
    class procedure SetRedirects(AllowRedirects: Boolean;
      MaxRedirects: Integer = DEFAULT_MAX_REDIRECTS); static;
    class function GetAllowRedirects: Boolean; static;
    class function GetMaxRedirects: Integer; static;

    { Automatic retries for all Http requests (default 2 retries, 250 ms
      first delay, doubling). Only GET, HEAD, PUT, and DELETE are retried,
      on network errors (excluding timeouts and certificate failures),
      429, and 503. SetRetry(0, 0)
      disables. Sessions have their own SetRetry. }
    class procedure SetRetry(MaxRetries, BaseDelayMS: Integer); static;
    class function GetRetryCount: Integer; static;
    class function GetRetryDelay: Integer; static;

    { Connect timeout in milliseconds for all Http requests (default 3000).
      0 uses the operating system's default. Exceeding it raises
      ETimeoutError. Sessions have their own SetConnectTimeout. }
    class procedure SetConnectTimeout(Milliseconds: Integer); static;
    class function GetConnectTimeout: Integer; static;

    { Read HTTP_PROXY, HTTPS_PROXY and NO_PROXY by default. Explicit
      proxies take priority. This affects stateless calls only. }
    class procedure SetTrustEnv(Enabled: Boolean); static;
    class function GetTrustEnv: Boolean; static;
    { HTTP forward proxy with optional Basic authentication. HTTPS uses
      CONNECT. SetProxy('', 0) clears the override. }
    class procedure SetProxy(const Host: string; Port: Integer;
      const UserName: string = ''; const Password: string = ''); static;
  end;

{ Short key/value helper for headers, query parameters, forms, and multipart data. }
function KV(const Key, Value: string): TKeyValue;
{ Authorization header for HTTP Basic auth. }
function KVBasic(const UserName, Password: string): TKeyValue;
{ Answer a server's Digest challenge. Pass this helper in Headers only. }
function KVDigest(const UserName, Password: string): TKeyValue;
{ Authorization header for a bearer token. }
function KVBearer(const Token: string): TKeyValue;

{ Loads OpenSSL if it is not loaded yet. HTTPS and Digest call this
  automatically; call it at startup to fail fast on a missing OpenSSL.
  Raises ERequestError with setup hints on failure. }
procedure EnsureSSL;

{ Building blocks shared with Request.Session. Applications normally use
  Http or THttpSession instead. }

{ Apply per-call headers, including a possible authentication override. }
procedure ApplyRequestHeaders(Client: TFPHTTPClient;
  const Headers: array of TKeyValue; Replace: Boolean);
{ Shared by Http.Prepare and THttpSession.Prepare. }
function BuildPreparedRequest(const Method, URL, Body, ContentType: string;
  const Defaults, Headers, Params: array of TKeyValue; Digest: PDigestAuth): TPreparedRequest;
function ExecutePreparedRequest(Client: TRequestHTTPClient; const Prepared: TPreparedRequest;
  MaxRetries, RetryDelayMS: Integer): TResponse;
{ Check the user name before changing authentication settings. }
procedure ValidateDigestUser(const UserName: string);
{ Validate paths before replacing the configured client identity. }
function ClientCertificateFiles(const CertificateFile, KeyFile: string): TClientCertificateFiles;

{ Runs one request on Client (any status is returned) and maps transport
  failures to ERequestError, ENetworkError, or ETimeoutError. Retries as
  described for THttp.SetRetry when MaxRetries > 0. }
function ExecuteRequest(Client: TFPHTTPClient; const Method, URL: string;
  Body: TStream; MaxRetries: Integer = 0;
  RetryDelayMS: Integer = 0): TResponse; overload;
{ Like ExecuteRequest, but writes a 2xx response body to Target and reports
  progress (either callback may be nil); Response.Text is then empty. Any
  other body stays in Response.Text. No retry once body bytes were written. }
function ExecuteRequest(Client: TFPHTTPClient; const Method, URL: string;
  Body, Target: TStream; OnProgress: TProgressProc;
  OnProgressEvent: TProgressEvent; MaxRetries: Integer = 0;
  RetryDelayMS: Integer = 0): TResponse; overload;
{ Parses an HTTP or cookie date such as "Wed, 21 Oct 2015 07:28:00 GMT" or
  "Wednesday, 21-Oct-15 07:28:00 GMT" into a UTC TDateTime. }
function TryParseHTTPDate(const S: string; out Value: TDateTime): Boolean;
{ Compares scheme, host and effective port of two absolute HTTP(S) URLs. }
function SameHTTPOrigin(const Source, Dest: string): Boolean; overload;
function SameHTTPOrigin(const A, B: TURI): Boolean; overload;
{ Validate before assigning FPC's byte-sized redirect limit. }
function CheckedRedirectLimit(Limit: Integer): Byte;
{ Remove explicit Authorization and Cookie headers on a change of origin.
  Reject HTTPS downgrades before FPC can resend any request data. }
procedure DropAuthOnHostChange(Client: TFPHTTPClient; const Source,
  Dest: string);
{ Check settings before changing the current proxy or closing pooled sockets. }
procedure ValidateProxy(const Host: string; Port: Integer);
{ A bare TFPHTTPClient lacks Request-FP's CONNECT socket handling. }
procedure CheckProxySupport(Client: TFPHTTPClient; const URL: string);
{ Appends URL-encoded Params to URL. }
function AppendQueryParams(const URL: string;
  const Params: array of TKeyValue): string;
{ Encodes Fields as application/x-www-form-urlencoded. }
function EncodeFormFields(const Fields: array of TKeyValue): string;
{ Builds a multipart/form-data body. Files values are file paths; they are
  opened now and read from disk while sending, so large files are not loaded
  into memory. The caller frees the result, which closes the files. Raises
  ERequestError if a file cannot be opened. }
function BuildMultipartBody(const Fields, Files: array of TKeyValue;
  out ContentType: string): TStream;



const
  Http: THttp = ();
  
implementation

uses
  ssockets, DateUtils, base64, Request.Proxy, Request.Compression,
  Request.Encoding;

{ FPC 3.2.x exposes the OpenSSL library names as writable variables
  (DLLSSLName, DLLUtilName, DLLVersions). FPC 3.3.1 (main, used by
  Unleashed Pascal) replaced them with constants that already list
  OpenSSL 3 first, so the name overrides below only apply to the old loader. }
{$IF DECLARED(DLLSSLName)}
  {$DEFINE LEGACY_OPENSSL_LOADER}
{$ENDIF}

const
  FORM_CONTENT_TYPE = 'application/x-www-form-urlencoded';
  DEFAULT_ACCEPT_ENCODING = 'gzip, deflate';
  TIMEOUT_TOLERANCE_MS = 50;
  { Longest Retry-After waited for when the I/O timeout is 0 (no limit). }
  MAX_RETRY_WAIT_MS = 60000;

var
  SSLInitialized: Boolean = False;
  GDefaultTimeout: Integer = 30000;
  GDefaultCABundle: string = '';
  GClientCertificate: TClientCertificateFiles;
  GAllowRedirects: Boolean = True;
  GMaxRedirects: Byte = DEFAULT_MAX_REDIRECTS;
  GRetryCount: Integer = DEFAULT_RETRY_COUNT;
  GRetryDelay: Integer = DEFAULT_RETRY_DELAY_MS;
  GConnectTimeout: Integer = 3000;
  GProxy: TProxySettings;
  GTrustEnv: Boolean = True;
  {$IF DEFINED(DARWIN) AND NOT DEFINED(LEGACY_OPENSSL_LOADER)}
  { Full paths to a Homebrew/MacPorts OpenSSL 3, tried before FPC's default search. }
  GDarwinSSLLib: string = '';
  GDarwinCryptoLib: string = '';
  {$ENDIF}

function ReadBodyBytes(AStream: TStream): string;
var
  Len: SizeInt;
begin
  Len := AStream.Size;
  SetLength(Result, Len);
  if Len > 0 then
  begin
    AStream.Position := 0;
    AStream.ReadBuffer(Result[1], Len);
  end;
end;
  
function EncodeURIComponent(const S: string): string;
var
  Bytes: UTF8String;
  I: SizeInt;
  B: Byte;
begin
  // Keep UTF-8 input intact. UTF8Encode would round-trip it through the
  // system Unicode manager, which can interpret each byte as a character.
  Bytes := S;
  Result := '';
  for I := 1 to Length(Bytes) do
  begin
    B := Byte(Bytes[I]);
    if Chr(B) in [
      'A'..'Z','a'..'z','0'..'9','-','_','.','~'
    ] then
      Result := Result + Chr(B)
    else if B = Ord(' ') then
      Result := Result + '%20'
    else
      Result := Result + '%' + IntToHex(B, 2);
  end;
end;

function EncodeFormFields(const Fields: array of TKeyValue): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(Fields) do
  begin
    if Result <> '' then
      Result := Result + '&';
    Result := Result + EncodeURIComponent(Fields[I].Key) + '=' +
      EncodeURIComponent(Fields[I].Value);
  end;
end;

{$IFDEF WINDOWS}
function EnumProcessModules(hProcess: THandle; lphModule: LPDWORD; cb: DWORD; var lpcbNeeded: DWORD): BOOL; stdcall; external 'psapi.dll';

function FindSSLDLLPath(const SearchTerm: string): string;
var
  Modules: array[0..1023] of HMODULE;
  cbNeeded: DWORD;
  i, ModuleCount: Integer;
  ModulePath: array[0..MAX_PATH] of Char;
  PathStr, FileName: string;
begin
  Result := '';

  if EnumProcessModules(GetCurrentProcess, @Modules[0], SizeOf(Modules), cbNeeded) then
  begin
    ModuleCount := cbNeeded div SizeOf(HMODULE);
    for i := 0 to ModuleCount - 1 do
    begin
      if GetModuleFileName(Modules[i], ModulePath, MAX_PATH) > 0 then
      begin
        PathStr := string(ModulePath);
        FileName := ExtractFileName(LowerCase(PathStr));

        // Look for DLLs containing the search term (e.g., "libssl" or "libcrypto")
        if Pos(LowerCase(SearchTerm), FileName) > 0 then
        begin
          Result := PathStr;
          Exit;
        end;
      end;
    end;
  end;
end;

{$IFDEF LEGACY_OPENSSL_LOADER}
procedure ConfigureOpenSSL3LibraryNames;
begin
  { FPC 3.2.2 supports the OpenSSL 3 API, but its Windows loader still
    searches for legacy and OpenSSL 1.1 DLL names. Use OpenSSL 3 as the
    primary candidate while leaving FPC's existing fallback names intact. }
  {$IFDEF CPU64}
  DLLSSLName := 'libssl-3-x64.dll';
  DLLUtilName := 'libcrypto-3-x64.dll';
  {$ELSE}
  DLLSSLName := 'libssl-3.dll';
  DLLUtilName := 'libcrypto-3.dll';
  {$ENDIF}
end;
{$ENDIF}
{$ENDIF}

{$IF DEFINED(UNIX) AND DEFINED(LEGACY_OPENSSL_LOADER)}
procedure ConfigureOpenSSL3Versions;
var
  I: Integer;
begin
  { FPC 3.2.2 tries the unversioned library (from the -dev package), then
    1.1 and older, but never OpenSSL 3 (".3"). Insert ".3" right after the
    unversioned name and drop the oldest 0.9.x entry. Newer FPC versions
    that already list ".3" are left alone. }
  for I := Low(DLLVersions) to High(DLLVersions) do
    if DLLVersions[I] = '.3' then
      Exit;
  for I := High(DLLVersions) downto Low(DLLVersions) + 2 do
    DLLVersions[I] := DLLVersions[I - 1];
  DLLVersions[Low(DLLVersions) + 1] := '.3';
end;
{$ENDIF}

{$IFDEF DARWIN}
procedure ConfigureDarwinOpenSSLPath;
const
  { Homebrew (Apple silicon, Intel) and MacPorts install locations. macOS
    does not search these by default, and its own libcrypto must not be
    loaded by applications. }
  Dirs: array[0..2] of string = (
    '/opt/homebrew/opt/openssl@3/lib/',
    '/usr/local/opt/openssl@3/lib/',
    '/opt/local/lib/');
var
  I: Integer;
begin
  for I := Low(Dirs) to High(Dirs) do
    if FileExists(Dirs[I] + 'libssl.3.dylib') and
       FileExists(Dirs[I] + 'libcrypto.3.dylib') then
    begin
      {$IFDEF LEGACY_OPENSSL_LOADER}
      DLLSSLName := Dirs[I] + 'libssl';
      DLLUtilName := Dirs[I] + 'libcrypto';
      {$ELSE}
      { The newer loader takes explicit names as full file names. }
      GDarwinSSLLib := Dirs[I] + 'libssl.3.dylib';
      GDarwinCryptoLib := Dirs[I] + 'libcrypto.3.dylib';
      {$ENDIF}
      Exit;
    end;
end;
{$ENDIF}

function SSLSetupHint: string;
begin
  {$IFDEF WINDOWS}
  Result :=
    'Install OpenSSL and copy the required DLLs to your executable folder or add to PATH:' + LineEnding +
    {$IFDEF CPU64}
    '  This is a 64-bit executable. You need 64-bit DLLs:' + LineEnding +
    '  OpenSSL 1.1.x: libssl-1_1-x64.dll and libcrypto-1_1-x64.dll' + LineEnding +
    '  OpenSSL 3.x: libssl-3-x64.dll and libcrypto-3-x64.dll' + LineEnding +
    {$ELSE}
    '  This is a 32-bit executable. You need 32-bit DLLs:' + LineEnding +
    '  OpenSSL 1.1.x: libssl-1_1.dll and libcrypto-1_1.dll' + LineEnding +
    '  OpenSSL 3.x: libssl-3.dll and libcrypto-3.dll' + LineEnding +
    {$ENDIF}
    'Install via: choco install openssl OR scoop install openssl' + LineEnding +
    'Or download from: https://slproweb.com/products/Win32OpenSSL.html' + LineEnding +
    'IMPORTANT: Ensure DLL architecture (32-bit vs 64-bit) matches your executable!';
  {$ELSE}
  {$IFDEF DARWIN}
  Result :=
    'Install OpenSSL 3 with Homebrew: brew install openssl@3' + LineEnding +
    '(or MacPorts: sudo port install openssl3).';
  {$ELSE}
  Result :=
    'Install the OpenSSL 3 libraries:' + LineEnding +
    'On Ubuntu/Debian: sudo apt-get install libssl3' + LineEnding +
    'On Fedora/RHEL: sudo dnf install openssl-libs';
  {$ENDIF}
  {$ENDIF}
end;

procedure EnsureSSL;
var
  ErrorMsg: string;
  {$IF DEFINED(DEBUG) AND DEFINED(WINDOWS)}
  SSLPath, CryptoPath: string;
  {$ENDIF}
begin
  if SSLInitialized then
    Exit;

  try
    {$IFDEF DEBUG}
    WriteLn('[DEBUG] Initializing OpenSSL...');
    {$ENDIF}

    {$IF DEFINED(DARWIN) AND NOT DEFINED(LEGACY_OPENSSL_LOADER)}
    if (GDarwinSSLLib <> '') and InitSSLInterface(GDarwinSSLLib, GDarwinCryptoLib) then
      // Loaded from Homebrew/MacPorts
    else
    {$ENDIF}
    if not InitSSLInterface then
      raise ERequestError.Create('Could not load the OpenSSL libraries');
    SSLInitialized := True;

    {$IFDEF DEBUG}
    begin
      WriteLn('[DEBUG] OpenSSL initialized successfully');
      {$IFDEF WINDOWS}
      // Find the actual loaded SSL DLLs by searching all loaded modules
      SSLPath := FindSSLDLLPath('libssl');
      CryptoPath := FindSSLDLLPath('libcrypto');

      if SSLPath <> '' then
        WriteLn('[DEBUG] libssl loaded from: ', SSLPath)
      else
        WriteLn('[DEBUG] WARNING: Could not determine libssl DLL path');

      if CryptoPath <> '' then
        WriteLn('[DEBUG] libcrypto loaded from: ', CryptoPath)
      else
        WriteLn('[DEBUG] WARNING: Could not determine libcrypto DLL path');
      {$ENDIF}

      try
        WriteLn('[DEBUG] OpenSSL version: ', OpenSSLGetVersion(0));
      except
        on E: Exception do
          WriteLn('[DEBUG] ERROR getting OpenSSL version: ', E.Message);
      end;
    end;
    {$ENDIF}
  except
    on E: Exception do
    begin
      ErrorMsg := 'OpenSSL initialization failed: ' + E.Message + LineEnding +
                  SSLSetupHint;
      {$IFDEF DEBUG}
      WriteLn(ErrorMsg);
      {$ENDIF}
      raise ERequestError.Create(ErrorMsg);
    end;
  end;
end;

{ TKeyValue }

class function TKeyValue.Create(const AKey, AValue: string): TKeyValue;
begin
  Result := Default(TKeyValue);
  Result.Key := AKey;
  Result.Value := AValue;
end;

function KV(const Key, Value: string): TKeyValue;
begin
  Result := TKeyValue.Create(Key, Value);
end;

function KVBasic(const UserName, Password: string): TKeyValue;
begin
  Result := KV('Authorization', 'Basic ' +
    EncodeStringBase64(UserName + ':' + Password));
end;

procedure ValidateDigestUser(const UserName: string);
var
  C: Char;
begin
  if UserName = '' then
    raise ERequestError.Create('HTTP Digest requires a user name');
  for C in UserName do
    if C in [':', #0..#31, #127] then
      raise ERequestError.Create('Invalid character in HTTP Digest user name');
end;

function KVDigest(const UserName, Password: string): TKeyValue;
begin
  ValidateDigestUser(UserName);
  // Neither field of the public key/value pair should expose credentials.
  Result := KV('Authorization', '');
  Result.FDigestUser := UserName;
  Result.FDigestPassword := Password;
end;

procedure ApplyRequestHeaders(Client: TFPHTTPClient;
  const Headers: array of TKeyValue; Replace: Boolean);
var
  I, Index: Integer;
  C: TRequestHTTPClient;
begin
  for I := 0 to High(Headers) do
  begin
    if SameText(Headers[I].Key, 'Authorization') and (Client is TRequestHTTPClient) then
    begin
      C := TRequestHTTPClient(Client);
      C.Digest := nil;
      Index := C.IndexOfHeader('Authorization');
      if Index >= 0 then C.RequestHeaders.Delete(Index);
      if Headers[I].FDigestUser <> '' then
      begin
        C.RequestDigest.Init(Headers[I].FDigestUser, Headers[I].FDigestPassword);
        C.Digest := @C.RequestDigest;
        Continue;
      end;
    end;
    if Replace then
      Client.AddHeader(Headers[I].Key, Headers[I].Value)
    else
      Client.RequestHeaders.Add(Headers[I].Key + ': ' + Headers[I].Value);
  end;
end;

function KVBearer(const Token: string): TKeyValue;
begin
  Result := KV('Authorization', 'Bearer ' + Token);
end;

{ TPreparedRequest }

procedure CheckToken(const Value, Kind: string);
var
  C: Char;
begin
  if Value = '' then raise ERequestError.Create('Missing HTTP ' + Kind);
  for C in Value do
    if not (C in ['a'..'z', 'A'..'Z', '0'..'9', '!', '#', '$', '%', '&',
        '''', '*', '+', '-', '.', '^', '_', #96, '|', '~']) then
      raise ERequestError.Create('Invalid HTTP ' + Kind);
end;

procedure TPreparedRequest.SetMethod(const Value: string);
begin
  CheckToken(Value, 'method');
  FMethod := UpperCase(Value);
end;

procedure TPreparedRequest.SetURL(const Value: string);
var
  C: Char;
  Dest, Source: TURI;
begin
  for C in Value do
    if C in [#0..' ', #127] then
      raise ERequestError.Create('Encode spaces and control characters in request URLs');
  Dest := ParseURI(Value, False);
  if (Dest.Host = '') or not (SameText(Copy(Value, 1, 7), 'http://') or
      SameText(Copy(Value, 1, 8), 'https://')) then
    raise ERequestError.Create('A prepared request needs an absolute HTTP or HTTPS URL');
  if (Dest.Username <> '') or (Dest.Password <> '') then
    raise ERequestError.Create('Use an Authorization header instead of URL credentials');
  if FURL <> '' then
  begin
    Source := ParseURI(FURL, False);
    if not SameHTTPOrigin(Source, Dest) then
      raise ERequestError.Create('Prepare a new request for a different origin');
    if (HeaderIndex('Cookie') >= 0) and
       (Source.Path + Source.Document <> Dest.Path + Dest.Document) then
      raise ERequestError.Create('Prepare a new request to select cookies for a different path');
  end;
  FURL := Value;
end;

procedure TPreparedRequest.SetBodyBytes(const Value: string);
begin
  FBody := Value;
  FHasBody := True;
end;

procedure TPreparedRequest.SetBody(const Data, ContentType: string);
begin
  if ContentType = '' then
    RemoveHeader('Content-Type')
  else
    SetHeader('Content-Type', ContentType);
  SetBodyBytes(Data);
end;

procedure TPreparedRequest.ClearBody;
begin
  FBody := '';
  FHasBody := False;
  RemoveHeader('Content-Type');
end;

function TPreparedRequest.HeaderIndex(const Name: string): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FHeaders) do
    if SameText(FHeaders[I].Key, Name) then Exit(I);
  Result := -1;
end;

function TPreparedRequest.HeaderNames: TStringArray;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(FHeaders) + Ord(FHasBody));
  for I := 0 to High(FHeaders) do
    Result[I] := FHeaders[I].Key;
  if FHasBody then Result[High(Result)] := 'Content-Length';
end;

function TPreparedRequest.HeaderValue(const Name: string): string;
var
  I: Integer;
begin
  // FPC writes this from the stream size on every send.
  if FHasBody and SameText(Name, 'Content-Length') then
    Exit(IntToStr(Length(FBody)));
  I := HeaderIndex(Name);
  if I < 0 then Exit('');
  Result := FHeaders[I].Value;
end;

procedure TPreparedRequest.SetHeader(const Name, Value: string);
var
  C: Char;
  I: Integer;
begin
  CheckToken(Name, 'header name');
  if SameText(Name, 'Host') or SameText(Name, 'Content-Length') or
     SameText(Name, 'Transfer-Encoding') then
    raise ERequestError.Create(Name + ' is managed by the HTTP client');
  for C in Value do
    if C in [#0..#8, #10..#31, #127] then
      raise ERequestError.Create('Invalid HTTP header value');
  if SameText(Name, 'Authorization') then FDigest := Default(TDigestAuth);
  I := HeaderIndex(Name);
  if I < 0 then
  begin
    I := Length(FHeaders);
    SetLength(FHeaders, I + 1);
  end
  else
    // Record assignment shares dynamic arrays. Detach before replacing an item.
    FHeaders := Copy(FHeaders);
  FHeaders[I] := KV(Name, Value);
end;

procedure TPreparedRequest.RemoveHeader(const Name: string);
var
  I: Integer;
begin
  if SameText(Name, 'Authorization') then FDigest := Default(TDigestAuth);
  I := HeaderIndex(Name);
  if I >= 0 then Delete(FHeaders, I, 1);
end;

function BuildPreparedRequest(const Method, URL, Body, ContentType: string;
  const Defaults, Headers, Params: array of TKeyValue; Digest: PDigestAuth): TPreparedRequest;
var
  H: TKeyValue;
begin
  Result := Default(TPreparedRequest);
  Result.Method := Method;
  Result.URL := AppendQueryParams(URL, Params);
  Result.SetHeader('User-Agent', DEFAULT_USER_AGENT);
  Result.SetHeader('Accept-Encoding', DEFAULT_ACCEPT_ENCODING);
  for H in Defaults do Result.SetHeader(H.Key, H.Value);
  if Body <> '' then Result.SetBody(Body, ContentType);
  if Assigned(Digest) then
  begin
    Result.FDigest := Digest^;
    // Nonces and counters belong to a single conversation, never to copies.
    Result.FDigest.ForgetChallenge;
  end;
  for H in Headers do
    if SameText(H.Key, 'Authorization') and (H.FDigestUser <> '') then
    begin
      Result.RemoveHeader('Authorization');
      Result.FDigest.Init(H.FDigestUser, H.FDigestPassword);
    end
    else
      Result.SetHeader(H.Key, H.Value);
end;

procedure ApplyPreparedHeaders(Client: TRequestHTTPClient; const Prepared: TPreparedRequest);
begin
  if (Prepared.Method = '') or (Prepared.URL = '') then
    raise ERequestError.Create('Call Prepare before sending a request');
  ApplyRequestHeaders(Client, Prepared.FHeaders, True);
  if Prepared.FDigest.Enabled then
  begin
    Client.RequestDigest := Prepared.FDigest;
    Client.Digest := @Client.RequestDigest;
  end;
end;

{ TResponse }

// Advanced record management: TResponse uses Initialize, Finalize, and Copy operators
// to ensure automatic cleanup of owned TJSONData and safe assignment/copying.
class operator TResponse.Initialize(var Response: TResponse);
begin
  // Called automatically when a TResponse is created
  Response.FContent := '';
  Response.FHeaders := '';
  Response.FUnsupportedCoding := False;
  Response.FJSON := nil;  // Will be created on-demand in GetJSON
  Response.StatusCode := 0;
  Response.Stopped := False;
end;

class operator TResponse.Finalize(var Response: TResponse);
begin
  {$IFDEF DEBUG}
  WriteLn('[DEBUG] TResponse.Finalize called');
  {$ENDIF}

  // Called automatically when a TResponse goes out of scope or is freed
  if Assigned(Response.FJSON) then
    Response.FJSON.Free;
  Response.FJSON := nil;
end;

class operator TResponse.Copy(constref Source: TResponse; var Dest: TResponse);
begin
  if @Source = @Dest then
    Exit;
  if Assigned(Dest.FJSON) then
    Dest.FJSON.Free;
  Dest.FContent := Source.FContent;
  Dest.FHeaders := Source.FHeaders;
  Dest.FEncoding := Source.FEncoding;
  Dest.FText := Source.FText;
  Dest.FUnsupportedCoding := Source.FUnsupportedCoding;
  Dest.StatusCode := Source.StatusCode;
  Dest.Stopped := Source.Stopped;
  Dest.URL := Source.URL;
  Dest.History := System.Copy(Source.History);
  Dest.FJSON := nil; // Prevent double-free
end;

function TResponse.GetOK: Boolean;
begin
  Result := IsSuccessStatus;
end;

function TResponse.IsRedirect: Boolean;
begin
  Result := TFPHTTPClient.IsRedirect(StatusCode) and (HeaderValue('Location') <> '');
end;

procedure TResponse.ResetDecoding;
begin
  FEncoding := '';
  FText := '';
  FreeAndNil(FJSON);
end;

procedure TResponse.SetContent(const AContent: string; AJSON: TJSONData = nil);
begin
  ResetDecoding;
  FUnsupportedCoding := False;
  FContent := AContent;
  FJSON := AJSON;
end;

function TResponse.GetEncoding: string;
begin
  if (FEncoding = '') and (FText = '') and not FUnsupportedCoding then
    FEncoding := DetectEncoding(FContent, HeaderValue('Content-Type'), FText);
  Result := FEncoding;
end;

procedure TResponse.SetEncoding(const Value: string);
var
  Name: string;
begin
  Name := NormalizeEncoding(Value);
  if (Value <> '') and (Name = '') then
    raise ERequestError.CreateFmt('Unsupported response encoding: %s', [Value]);
  ResetDecoding;
  FEncoding := Name;
end;

function TResponse.GetText: string;
var
  Name: string;
begin
  if (FText = '') and (FContent <> '') then
  begin
    Name := GetEncoding;
    if FText = '' then FText := DecodeText(FContent, Name);
  end;
  Result := FText;
end;

{ FPC 3.2's scanner can convert a single \u escape through the system code
  page or truncate two adjacent escapes to four bytes. Expand non-ASCII
  BMP characters only. Leave syntax, surrogate pairs and validation to FPC. }
function PrepareJSON(const Body: string): string;
var
  I, N: SizeInt;
  Code: Word;
  Encoded: RawByteString;
begin
  if Pos('\u', Body) = 0 then Exit(Body);
  SetLength(Result, Length(Body));
  I := 1;
  N := 0;
  while I <= Length(Body) do
  begin
    if (Body[I] = '\') and (I < Length(Body)) then
    begin
      if (Body[I+1] = 'u') and (Length(Body) - I >= 5) and
         (HexToBin(@Body[I+2], PChar(@Code), 2) = 2) then
      begin
        Code := BEtoN(Code);
        if (Code >= $80) and ((Code < $D800) or (Code > $DFFF)) then
        begin
          Encoded := UTF8Encode(UnicodeString(WideChar(Code)));
          Move(Encoded[1], Result[N+1], Length(Encoded));
          Inc(N, Length(Encoded));
          Inc(I, 6);
          Continue;
        end;
      end;
      // Consume the escape together so a literal \\ never starts a \u.
      Inc(N);
      Result[N] := Body[I];
      Inc(I);
    end;
    Inc(N);
    Result[N] := Body[I];
    Inc(I);
  end;
  SetLength(Result, N);
end;

type
  { With joUTF8 the scanner already returns UTF-8. The FPC 3.2 reader can
    convert those bytes again through a lossy system string manager.
    Preserve the scanner's bytes for both keys and values. }
  TResponseJSONParser = class(TJSONParser)
  private
    function UTF8Token: TJSONStringType;
  protected
    procedure KeyValue(const AKey: TJSONStringType); override;
    procedure StringValue(const AValue: TJSONStringType); override;
  end;

function TResponseJSONParser.UTF8Token: TJSONStringType;
var
  Token: RawByteString;
begin
  Token := CurrentTokenString;
  SetCodePage(Token, CP_UTF8, False);
  Result := Token;
end;

procedure TResponseJSONParser.KeyValue(const AKey: TJSONStringType);
begin
  inherited KeyValue(UTF8Token);
end;

procedure TResponseJSONParser.StringValue(const AValue: TJSONStringType);
begin
  inherited StringValue(UTF8Token);
end;

function TResponse.GetJSON: TJSONData;
var
  Parser: TJSONParser;
  Body: string;
begin
  if not Assigned(FJSON) then
  begin
    Body := GetText;
    if Body = '' then Exit(nil);
    try
      Parser := TResponseJSONParser.Create(PrepareJSON(Body), [joUTF8]);
      try
        FJSON := Parser.Parse;
      finally
        Parser.Free;
      end;
    except
      on E: Exception do
        raise ERequestError.Create('JSON Parse Error: ' + E.Message);
    end;
  end;
  Result := FJSON;
end;

function TResponse.TryJSON(out Value: TJSONData): Boolean;
begin
  try
    Value := GetJSON;
  except
    on E: ERequestError do
      Value := nil;
  end;
  Result := Assigned(Value);
end;

function TResponse.HeaderValue(const Name: string): string;
var
  Lines: TStringList;
  I, P: Integer;
  Key, Value: string;
begin
  Result := '';
  Lines := TStringList.Create;
  try
    Lines.Text := FHeaders;
    for I := 0 to Lines.Count - 1 do
    begin
      P := Pos(':', Lines[I]);
      if P > 0 then
      begin
        Key := Trim(Copy(Lines[I], 1, P - 1));
        Value := Trim(Copy(Lines[I], P + 1, MaxInt));
        if SameText(Key, Name) then
        begin
          Result := Value;
          Exit;
        end;
      end;
    end;
  finally
    Lines.Free;
  end;
end;

function TResponse.HeaderValues(const Name: string): TStringArray;
var
  Lines: TStringList;
  I, P, N: Integer;
begin
  Result := nil;
  N := 0;
  Lines := TStringList.Create;
  try
    Lines.Text := FHeaders;
    for I := 0 to Lines.Count - 1 do
    begin
      P := Pos(':', Lines[I]);
      if (P > 0) and SameText(Trim(Copy(Lines[I], 1, P - 1)), Name) then
      begin
        SetLength(Result, N + 1);
        Result[N] := Trim(Copy(Lines[I], P + 1, MaxInt));
        Inc(N);
      end;
    end;
  finally
    Lines.Free;
  end;
end;

function TResponse.HeaderNames: TStringArray;
var
  Lines, Seen: TStringList;
  I, P: Integer;
  Key: string;
begin
  Result := nil;
  Lines := TStringList.Create;
  Seen := TStringList.Create;
  try
    Seen.CaseSensitive := False;
    Lines.Text := FHeaders;
    for I := 0 to Lines.Count - 1 do
    begin
      P := Pos(':', Lines[I]);
      if P <= 0 then
        Continue;
      Key := Trim(Copy(Lines[I], 1, P - 1));
      if (Key <> '') and (Seen.IndexOf(Key) < 0) then
      begin
        Seen.Add(Key);
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := Key;
      end;
    end;
  finally
    Seen.Free;
    Lines.Free;
  end;
end;

procedure TResponse.SetHeadersText(const AHeaders: string);
begin
  ResetDecoding;
  FHeaders := AHeaders;
end;

function TResponse.IsSuccessStatus: Boolean;
begin
  Result := (StatusCode >= 200) and (StatusCode <= 299);
end;

procedure TResponse.RaiseForStatus;
begin
  if not IsSuccessStatus then
    raise ERequestError.CreateFmt(
      'HTTP request returned non-success status %d', [StatusCode]);
end;

procedure TResponse.SaveToStream(Stream: TStream);
begin
  // FContent holds the decoded body bytes. Avoid character conversion.
  if Length(FContent) > 0 then
    Stream.WriteBuffer(Pointer(FContent)^, Length(FContent));
end;

function TResponse.Bytes: TBytes;
begin
  Result := nil;
  SetLength(Result, Length(FContent));
  if Length(FContent) > 0 then
    Move(Pointer(FContent)^, Result[0], Length(FContent));
end;

procedure TResponse.SaveToFile(const FilePath: string);
var
  FS: TFileStream;
begin
  FS := TFileStream.Create(FilePath, fmCreate);
  try
    SaveToStream(FS);
  finally
    FS.Free;
  end;
end;

function TRequestResult.GetOK: Boolean;
begin
  Result := Success and Response.IsSuccessStatus;
end;

{ Shared request pipeline }

function EffectivePort(const URI: TURI): Word;
begin
  Result := URI.Port;
  if Result = 0 then
    if SameText(URI.Protocol, 'https') then
      Result := 443
    else
      Result := 80;
end;

function SameHTTPOrigin(const Source, Dest: string): Boolean;
begin
  Result := SameHTTPOrigin(ParseURI(Source, False), ParseURI(Dest, False));
end;

function SameHTTPOrigin(const A, B: TURI): Boolean;
begin
  Result := (A.Host <> '') and SameText(A.Host, B.Host) and
    SameText(A.Protocol, B.Protocol) and (EffectivePort(A) = EffectivePort(B));
end;

procedure DropAuthOnHostChange(Client: TFPHTTPClient; const Source,
  Dest: string);
var
  NextURL, Name: string;
  Idx: Integer;
begin
  NextURL := Dest;
  if not IsAbsoluteURI(Dest) then
    ResolveRelativeURI(Source, Dest, NextURL);
  if SameHTTPOrigin(Source, NextURL) then
    Exit;
  Client.Cookies.Clear;
  for Idx := Client.RequestHeaders.Count - 1 downto 0 do
  begin
    Name := Trim(Client.RequestHeaders.Names[Idx]);
    if SameText(Name, 'Authorization') or SameText(Name, 'Cookie') then
      Client.RequestHeaders.Delete(Idx);
  end;
  if SameText(ParseURI(Source, False).Protocol, 'https') and
     not SameText(ParseURI(NextURL, False).Protocol, 'https') then
    raise ERequestError.Create('Refusing redirect from HTTPS to an insecure URL');
end;

procedure ValidateProxy(const Host: string; Port: Integer);
begin
  if (Host = '') and (Port = 0) then Exit;
  if (Trim(Host) = '') or (Pos('://', Host) > 0) or (Pos('@', Host) > 0) or
     (Pos(#0, Host) > 0) or (Pos(#13, Host) > 0) or (Pos(#10, Host) > 0) then
    raise EProxyError.Create('Use a proxy hostname without a scheme or credentials');
  if (Port < 1) or (Port > High(Word)) then
    raise EProxyError.Create('Proxy port must be between 1 and 65535');
end;

procedure CheckProxySupport(Client: TFPHTTPClient; const URL: string);
begin
  if (Client.Proxy.Host <> '') and not (Client is TRequestHTTPClient) and
      SameText(ParseURI(URL, False).Protocol, 'https') then
    raise EProxyError.Create('HTTPS proxy CONNECT requires a Request-FP client');
end;

type
  { Stateless callbacks shared by Request-FP clients. }
  TRequestGuard = class
  public
    procedure GetSocketHandler(Sender: TObject; const UseSSL: Boolean;
      out Handler: TSocketHandler);
    procedure HandleRedirect(Sender: TObject; const ASrc: string;
      var ADest: string);
  end;

procedure TRequestGuard.GetSocketHandler(Sender: TObject; const UseSSL: Boolean;
  out Handler: TSocketHandler);
var
  Verified: TVerifiedSocketHandler;
begin
  Handler := nil;
  if not UseSSL then
    Exit;
  // SendHop must have selected the tunnel before any HTTPS connection.
  if TFPHTTPClient(Sender).Proxy.Host <> '' then
    raise EProxyError.Create('HTTPS proxy CONNECT was not initialized');
  EnsureSSL;
  Verified := TVerifiedSocketHandler.Create;
  if Sender is TRequestHTTPClient then
  begin
    Verified.CABundle := TRequestHTTPClient(Sender).CABundle;
    if TRequestHTTPClient(Sender).UseClientCertificate then
      Verified.ClientCertificate := TRequestHTTPClient(Sender).ClientCertificate;
    Verified.Tunnel := TRequestHTTPClient(Sender).Tunnel;
  end;
  Handler := Verified;
end;

procedure TRequestGuard.HandleRedirect(Sender: TObject; const ASrc: string;
  var ADest: string);
begin
  DropAuthOnHostChange(TFPHTTPClient(Sender), ASrc, ADest);
end;

var
  GRequestGuard: TRequestGuard = nil;

function TryParseHTTPDate(const S: string; out Value: TDateTime): Boolean;
const
  Months: array[1..12] of string = ('jan', 'feb', 'mar', 'apr', 'may', 'jun',
    'jul', 'aug', 'sep', 'oct', 'nov', 'dec');
var
  Parts, TimeParts: TStringArray;
  Work: string;
  Day, Month, Year, H, M, Sec, I: Integer;
begin
  Result := False;
  Value := 0;
  Work := S;
  I := Pos(',', Work);
  if I > 0 then
    Work := Copy(Work, I + 1, MaxInt);
  Work := Trim(StringReplace(Work, '-', ' ', [rfReplaceAll]));
  Parts := Work.Split([' '], TStringSplitOptions.ExcludeEmpty);
  if Length(Parts) < 4 then
    Exit;
  if not TryStrToInt(Parts[0], Day) then
    Exit;
  Month := 0;
  for I := 1 to 12 do
    if SameText(Copy(Parts[1], 1, 3), Months[I]) then
      Month := I;
  if Month = 0 then
    Exit;
  if not TryStrToInt(Parts[2], Year) then
    Exit;
  if Year < 70 then
    Inc(Year, 2000)
  else if Year < 100 then
    Inc(Year, 1900);
  TimeParts := Parts[3].Split([':']);
  if (Length(TimeParts) <> 3) or not TryStrToInt(TimeParts[0], H) or
     not TryStrToInt(TimeParts[1], M) or not TryStrToInt(TimeParts[2], Sec) then
    Exit;
  Result := TryEncodeDateTime(Year, Month, Day, H, M, Sec, 0, Value);
end;

function HasHeader(const Headers: array of TKeyValue; const Name: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(Headers) do
    if SameText(Headers[I].Key, Name) then
      Exit(True);
  Result := False;
end;

function AppendQueryParams(const URL: string;
  const Params: array of TKeyValue): string;
var
  QueryStr, Fragment: string;
  P, QueryStart: SizeInt;
begin
  Result := URL;
  if Length(Params) = 0 then
    Exit;
  Fragment := '';
  P := Pos('#', URL);
  if P > 0 then
  begin
    Fragment := Copy(URL, P, MaxInt);
    Result := Copy(URL, 1, P - 1);
  end;
  QueryStr := EncodeFormFields(Params);
  QueryStart := Pos('?', Result);
  if QueryStart = 0 then
    Result := Result + '?'
  else if (QueryStart < Length(Result)) and (Result[Length(Result)] <> '&') then
    Result := Result + '&';
  Result := Result + QueryStr + Fragment;
end;

function LooksLikeNetworkError(const Msg: string): Boolean;
var
  L: string;
begin
  L := LowerCase(Msg);
  Result := (Pos('socket', L) > 0) or (Pos('connection', L) > 0) or
            (Pos('timeout', L) > 0) or (Pos('timed out', L) > 0);
end;

function CreateRequestError(E: Exception; ElapsedMS: QWord;
  TimeoutMS: Integer): ERequestError;
var
  Msg: string;
begin
  Msg := 'Network Error: ' + E.Message;
  if E is ESocketError then
  begin
    if ESocketError(E).Code = seConnectTimeOut then
      Exit(ETimeoutError.Create(Msg));
    Exit(ENetworkError.Create(Msg));
  end;
  if LooksLikeNetworkError(E.Message) then
  begin
    { FPC reports an I/O timeout as a generic socket read error, so treat a
      transport failure after the timeout has elapsed as a timeout. The
      tolerance covers the coarse tick (~16 ms) of GetTickCount64 on Windows. }
    if (TimeoutMS > 0) and
       (ElapsedMS + TIMEOUT_TOLERANCE_MS >= QWord(TimeoutMS)) then
      Exit(ETimeoutError.Create(Msg));
    Exit(ENetworkError.Create(Msg));
  end;
  Result := ERequestError.Create('HTTP Request Error: ' + E.Message);
end;

function RedirectLocation(Client: TFPHTTPClient): string;
begin
  if Client.IsRedirect(Client.ResponseStatusCode) then
    Result := Trim(Client.GetHeader(Client.ResponseHeaders, 'Location'))
  else
    Result := '';
end;

type
  { Unwind the decoder and HTTP reader immediately. Their normal cleanup
    closes the incomplete connection before RunRequest returns the headers. }
  EStopIteration = class(Exception);

constructor TBodyIterator.CreateChunks(SizeLimit: Integer; Func: TChunkFunc;
  Event: TChunkEvent);
begin
  inherited Create;
  if not Assigned(Func) and not Assigned(Event) then
    raise ERequestError.Create('Chunk callback cannot be nil');
  if SizeLimit <= 0 then
    raise ERequestError.Create('Chunk size must be positive');
  FLimit := SizeLimit;
  FChunkFunc := Func;
  FChunkEvent := Event;
end;

constructor TBodyIterator.CreateLines(SizeLimit: Integer; Func: TLineFunc;
  Event: TLineEvent);
begin
  inherited Create;
  if not Assigned(Func) and not Assigned(Event) then
    raise ERequestError.Create('Line callback cannot be nil');
  if SizeLimit <= 0 then
    raise ERequestError.Create('Line size limit must be positive');
  FLimit := SizeLimit;
  FLineFunc := Func;
  FLineEvent := Event;
  FPending := TMemoryStream.Create;
end;

destructor TBodyIterator.Destroy;
begin
  FPending.Free;
  inherited Destroy;
end;

function TBodyIterator.Read(var Buffer; Count: LongInt): LongInt;
begin
  Result := 0;
  raise EStreamError.Create('TBodyIterator is write-only');
end;

function TBodyIterator.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  Result := 0;
  raise EStreamError.Create('TBodyIterator cannot seek');
end;

function TBodyIterator.Write(const Buffer; Count: LongInt): LongInt;
begin
  Result := Count;
  if Count <= 0 then Exit;
  if Assigned(FPending) then
    WriteLines(@Buffer, Count)
  else
    WriteChunks(@Buffer, Count);
end;

procedure TBodyIterator.WriteChunks(Data: PByte; Count: Integer);
var
  Chunk: TBytes;
  N: Integer;
  More: Boolean;
begin
  while Count > 0 do
  begin
    N := Count;
    if N > FLimit then N := FLimit;
    // A callback can retain a chunk after this write returns.
    SetLength(Chunk, N);
    Move(Data^, Chunk[0], N);
    if Assigned(FChunkFunc) then
      More := FChunkFunc(Chunk)
    else
      More := FChunkEvent(Chunk);
    if not More then raise EStopIteration.Create('');
    Inc(Data, N);
    Dec(Count, N);
  end;
end;

procedure TBodyIterator.Append(Data: PByte; Count: Integer);
begin
  if Count = 0 then Exit;
  if FPending.Position + Count > FLimit then
    raise ERequestError.CreateFmt('Response line exceeds %d bytes', [FLimit]);
  FPending.WriteBuffer(Data^, Count);
end;

procedure TBodyIterator.EmitLine;
var
  Line: string;
  More: Boolean;
begin
  SetString(Line, PAnsiChar(FPending.Memory), FPending.Position);
  FPending.Position := 0;
  if Assigned(FLineFunc) then
    More := FLineFunc(Line)
  else
    More := FLineEvent(Line);
  if not More then raise EStopIteration.Create('');
end;

procedure TBodyIterator.WriteLines(Data: PByte; Count: Integer);
var
  Start, I: Integer;
begin
  Start := 0;
  // Emit on CR immediately, even if its optional LF arrives much later.
  if FSkipLF and (Data[0] = 10) then Inc(Start);
  FSkipLF := False;
  I := Start;
  while I < Count do
  begin
    if Data[I] in [10, 13] then
    begin
      Append(Data + Start, I - Start);
      EmitLine;
      if Data[I] = 13 then
      begin
        if I + 1 = Count then
          FSkipLF := True
        else if Data[I + 1] = 10 then
          Inc(I);
      end;
      Start := I + 1;
    end;
    Inc(I);
  end;
  Append(Data + Start, Count - Start);
end;

procedure TBodyIterator.Finish;
begin
  if Assigned(FPending) and (FPending.Position > 0) then
    EmitLine;
end;

type
  { A single response path for buffered requests and downloads. Position
    tracks wire bytes for HTTP framing. Received counts only decoded bytes
    delivered to the caller's stream, including for retry decisions. }
  TResponseSink = class(TStream)
  private
    FClient: TFPHTTPClient;
    FTarget: TStream;
    FBuffered: TMemoryStream;
    FDecoder: TContentDecoder;
    FFollowRedirects, FDiscardBody: Boolean;
    FUnsupportedCoding: Boolean;
    FWireBytes: Int64;
    FReceived: Int64;
    FTotal: Int64;
    FOnProgress: TProgressProc;
    FOnProgressEvent: TProgressEvent;
    procedure WriteDecoded(const Buffer; Count: LongInt);
  public
    constructor Create(AClient: TFPHTTPClient; ATarget: TStream;
      AOnProgress: TProgressProc; AOnProgressEvent: TProgressEvent);
    destructor Destroy; override;
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    procedure Reset;
    procedure Finish;
    property Buffered: TMemoryStream read FBuffered;
    property WireBytes: Int64 read FWireBytes;
    property Received: Int64 read FReceived;
  end;

constructor TResponseSink.Create(AClient: TFPHTTPClient; ATarget: TStream;
  AOnProgress: TProgressProc; AOnProgressEvent: TProgressEvent);
begin
  inherited Create;
  FClient := AClient;
  FFollowRedirects := AClient.AllowRedirect;
  FTarget := ATarget;
  FOnProgress := AOnProgress;
  FOnProgressEvent := AOnProgressEvent;
  FBuffered := TMemoryStream.Create;
end;

destructor TResponseSink.Destroy;
begin
  FDecoder.Free;
  FBuffered.Free;
  inherited Destroy;
end;

function TResponseSink.Read(var Buffer; Count: Longint): Longint;
begin
  Result := 0;
  raise EStreamError.Create('TResponseSink is write-only');
end;

function TResponseSink.Write(const Buffer; Count: Longint): Longint;
begin
  Result := Count;
  if Count <= 0 then
    Exit;
  // Headers are available only once the HTTP client starts writing a body.
  if FWireBytes = 0 then
  begin
    // Drain intermediate bodies for connection reuse without buffering,
    // decompressing or reporting them as part of the final download.
    FDiscardBody := FFollowRedirects and (RedirectLocation(FClient) <> '');
    if not FDiscardBody then
      FDecoder := TContentDecoder.ForHeaders(FClient.ResponseHeaders,
        @WriteDecoded, FUnsupportedCoding);
    if Assigned(FDecoder) then
      FTotal := -1
    else
      FTotal := StrToInt64Def(
        TFPHTTPClient.GetHeader(FClient.ResponseHeaders, 'Content-Length'), -1);
  end;
  Inc(FWireBytes, Count);
  if FDiscardBody then Exit;
  if Assigned(FDecoder) then
    FDecoder.Write(Buffer, Count)
  else
    WriteDecoded(Buffer, Count);
end;

procedure TResponseSink.WriteDecoded(const Buffer; Count: LongInt);
const
  MaxBufferedDecodedBytes = 64 * 1024 * 1024;
begin
  if (FTarget = nil) or (FClient.ResponseStatusCode < 200) or
    (FClient.ResponseStatusCode > 299) then
  begin
    if Assigned(FDecoder) and (FBuffered.Size + Count > MaxBufferedDecodedBytes) then
      raise EContentDecodingError.Create(
        'Decoded response exceeds 64 MiB in memory. Use Download or GetToStream for large files.');
    FBuffered.WriteBuffer(Buffer, Count);
    Exit;
  end;
  // A callback can consume data and then raise a network error. Retrying
  // that write would deliver the same bytes twice.
  Inc(FReceived, Count);
  FTarget.WriteBuffer(Buffer, Count);
  if Assigned(FOnProgress) then
    FOnProgress(FReceived, FTotal);
  if Assigned(FOnProgressEvent) then
    FOnProgressEvent(FReceived, FTotal);
end;

function TResponseSink.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  // The session pool queries Position to check the response boundary.
  if ((Origin = soBeginning) and (Offset <> FWireBytes)) or
    ((Origin <> soBeginning) and (Offset <> 0)) then
    raise EStreamError.Create('TResponseSink cannot seek');
  Result := FWireBytes;
end;

procedure TResponseSink.Reset;
begin
  FreeAndNil(FDecoder);
  FUnsupportedCoding := False;
  FBuffered.Clear;
  FWireBytes := 0;
  FReceived := 0;
end;

procedure TResponseSink.Finish;
begin
  if Assigned(FDecoder) then
    FDecoder.Finish;
  if FTarget is TBodyIterator then
    TBodyIterator(FTarget).Finish;
end;

{ TDownloadFile }

constructor TDownloadFile.Create(const AFilePath: string);
var
  ID: TGUID;
begin
  inherited Create;
  FFilePath := AFilePath;
  if CreateGUID(ID) <> 0 then
    raise ERequestError.Create('Cannot allocate a temporary download name');
  FPartPath := AFilePath + '.' + Copy(GUIDToString(ID), 2, 36) + '.part';
  try
    FStream := TFileStream.Create(FPartPath, fmCreate);
  except
    on E: Exception do
      raise ERequestError.Create('Cannot write download file "' +
        FPartPath + '": ' + E.Message);
  end;
end;

destructor TDownloadFile.Destroy;
begin
  FreeAndNil(FStream);
  if not FCommitted and FileExists(FPartPath) then
    SysUtils.DeleteFile(FPartPath);
  inherited Destroy;
end;

procedure TDownloadFile.Commit;
begin
  FreeAndNil(FStream);
  // Replace in a single filesystem operation so a failed rename keeps the old file.
  {$IFDEF WINDOWS}
  if not MoveFileExW(PWideChar(UnicodeString(FPartPath)),
    PWideChar(UnicodeString(FFilePath)), MOVEFILE_REPLACE_EXISTING) then
  {$ELSE}
  if not SysUtils.RenameFile(FPartPath, FFilePath) then
  {$ENDIF}
    raise ERequestError.CreateFmt('Cannot replace "%s": %s',
      [FFilePath, SysErrorMessage(GetLastOSError)]);
  FCommitted := True;
end;

{ FPC can return normally when a peer closes a fixed-length body early.
  HEAD and 204 have no body even when a length is advertised. }
procedure CheckResponseLength(Client: TFPHTTPClient; const Method: string;
  Received: Int64);
var
  Expected: Int64;
begin
  if SameText(Method, 'HEAD') or (Client.ResponseStatusCode = 204) then
    Exit;
  Expected := StrToInt64Def(Client.GetHeader(Client.ResponseHeaders,
    'Content-Length'), -1);
  if (Expected >= 0) and (Received <> Expected) then
    raise ENetworkError.CreateFmt(
      'Network Error: connection closed after %d of %d bytes',
      [Received, Expected]);
end;

function ResolveRedirect(const Source, Location: string): string;
var
  URI: TURI;
begin
  Result := Location;
  if not IsAbsoluteURI(Location) then
  begin
    // URIParser decodes escapes while resolving a path. Protect encoded
    // separators such as %2F and %26 so they keep their original meaning.
    if not ResolveRelativeURI(StringReplace(Source, '%', '%25', [rfReplaceAll]),
      StringReplace(Location, '%', '%25', [rfReplaceAll]), Result) then
      raise ERequestError.Create('Cannot resolve redirect location');
    Result := StringReplace(Result, '%25', '%', [rfReplaceAll]);
  end;
  URI := ParseURI(Result, False);
  if (URI.Host = '') or not (SameText(URI.Protocol, 'http') or
     SameText(URI.Protocol, 'https')) then
    raise ERequestError.Create('Invalid HTTP redirect destination');
end;

procedure PrepareRedirect(Client: TFPHTTPClient; var Method: string);
var
  I: Integer;
  Name: string;
begin
  if SameText(Method, 'HEAD') then Exit;
  case Client.ResponseStatusCode of
    301: if not SameText(Method, 'POST') then Exit;
    307, 308: Exit;
  end;
  // POST on 301 and any non-HEAD request on 302 or 303 become a bodyless GET.
  Method := 'GET';
  Client.RequestBody := nil;
  for I := Client.RequestHeaders.Count - 1 downto 0 do
  begin
    Name := Trim(Client.RequestHeaders.Names[I]);
    if SameText(Name, 'Content-Type') or SameText(Name, 'Content-Length') or
       SameText(Name, 'Transfer-Encoding') then
      Client.RequestHeaders.Delete(I);
  end;
end;

procedure SendHop(Client: TFPHTTPClient; const Method, URL: string;
  Sink: TResponseSink; Digest: PDigestAuth);
var
  URI: TURI;
  C: TRequestHTTPClient;
  HasProxy, UseTunnel: Boolean;
  I: Integer;

  procedure Exchange;
  var
    Index: Integer;
  begin
    if not Assigned(Digest) or not Digest^.HasChallenge then
    begin
      Client.HTTPMethod(Method, URL, Sink, []);
      Exit;
    end;
    EnsureSSL;
    // Ask FPC for the exact request target after configuring any tunnel.
    Client.AddHeader('Authorization', Digest^.Authorization(Method,
      TRequestHTTPClient(Client).RequestTarget(URL)));
    try
      Client.HTTPMethod(Method, URL, Sink, []);
    finally
      Index := Client.IndexOfHeader('Authorization');
      if Index >= 0 then Client.RequestHeaders.Delete(Index);
    end;
  end;

begin
  // Redirects can change the scheme, host or port. Resolve the route for
  // this exchange before deciding whether to forward or use CONNECT.
  URI := ParseURI(URL, False);
  if Client is TRequestHTTPClient then
  begin
    C := TRequestHTTPClient(Client);
    if C.UseEnvironmentProxy then
      C.ApplyProxy(EnvironmentProxy(URI.Protocol, URI.Host, EffectivePort(URI)));
  end;
  HasProxy := Client.Proxy.Host <> '';
  UseTunnel := HasProxy and SameText(URI.Protocol, 'https');
  // Proxy credentials belong only on the proxy-facing request.
  if not HasProxy or UseTunnel then
    for I := Client.RequestHeaders.Count - 1 downto 0 do
      if SameText(Trim(Client.RequestHeaders.Names[I]), 'Proxy-Authorization') then
        Client.RequestHeaders.Delete(I);
  if not UseTunnel then
  begin
    Exchange;
    Exit;
  end;

  CheckProxySupport(Client, URL);
  C := Client as TRequestHTTPClient;
  if URI.Host = '' then
    raise EProxyError.Create('Missing host for proxy CONNECT');
  C.Tunnel.Host := URI.Host;
  C.Tunnel.Port := EffectivePort(URI);
  if C.Proxy.UserName <> '' then
    C.Tunnel.Authorization := KVBasic(C.Proxy.UserName, C.Proxy.Password).Value;
  // FPC would otherwise send an absolute URL and proxy credentials inside
  // the tunnel. Route only the TCP connection through the proxy instead.
  C.Tunnel.ProxyHost := C.Proxy.Host;
  C.Proxy.Host := '';
  try
    Exchange;
  finally
    C.Proxy.Host := C.Tunnel.ProxyHost;
    C.Tunnel := Default(TConnectTarget);
  end;
end;

procedure SendAuthenticatedHop(Client: TFPHTTPClient; const Method, URL: string;
  Sink: TResponseSink; Digest: PDigestAuth);
const
  MaxChallenges = 2; // Initial challenge and one stale nonce replacement.
var
  Challenges: Integer;
begin
  Challenges := 0;
  repeat
    Sink.Reset;
    if Assigned(Client.RequestBody) then Client.RequestBody.Position := 0;
    SendHop(Client, Method, URL, Sink, Digest);
    if (Client.ResponseStatusCode <> 401) or Client.Terminated or
       not Assigned(Digest) then Exit;
    if (Challenges >= MaxChallenges) or
       not Digest^.AcceptChallenge(Client.ResponseHeaders, Challenges > 0) then
    begin
      Digest^.ForgetChallenge;
      Exit;
    end;
    Inc(Challenges);
    TRequestHTTPClient(Client).PrepareDigestRetry(URL);
  until False;
end;

{ One attempt starts at the original URL, even after a retry. Let FPC
  handle one exchange at a time so we can decide what to send on each hop. }
procedure FollowRedirects(Client: TFPHTTPClient; Sink: TResponseSink;
  var Method, URL: string; out History: TRedirectHistory);
var
  Hop: TRedirect;
  N: Integer;
  Digest: PDigestAuth;
  C: TRequestHTTPClient;
begin
  History := nil;
  Digest := nil;
  C := nil;
  if Client is TRequestHTTPClient then
  begin
    C := TRequestHTTPClient(Client);
    Digest := C.Digest;
    C.UseClientCertificate := C.ClientCertificate.CertificateFile <> '';
  end;
  repeat
    if Assigned(Digest) and (ParseURI(URL, False).Username <> '') then
      raise ERequestError.Create('Cannot combine HTTP Digest with URL credentials');
    SendAuthenticatedHop(Client, Method, URL, Sink, Digest);
    if not Sink.FFollowRedirects or Client.Terminated then Exit;
    Hop.Location := RedirectLocation(Client);
    if Hop.Location = '' then Exit;
    N := Length(History);
    if N >= Client.MaxRedirects then
      raise ETooManyRedirects.CreateFmt('Exceeded redirect limit of %d',
        [Client.MaxRedirects]);
    Hop.URL := URL;
    Hop.Method := Method;
    Hop.StatusCode := Client.ResponseStatusCode;
    Hop.NextURL := ResolveRedirect(URL, Hop.Location);
    if Assigned(Client.OnRedirect) then
      Client.OnRedirect(Client, URL, Hop.NextURL);
    if Hop.NextURL = '' then Exit;
    SetLength(History, N + 1);
    History[N] := Hop;
    // Credentials stay disabled even if a later hop returns to the origin.
    if Assigned(C) and (Assigned(Digest) or C.UseClientCertificate) and
       not SameHTTPOrigin(URL, Hop.NextURL) then
    begin
      Digest := nil;
      C.UseClientCertificate := False;
    end;
    PrepareRedirect(Client, Method);
    URL := Hop.NextURL;
  until False;
end;

function RunRequest(Client: TFPHTTPClient; const Method, URL: string;
  Body: TStream; Sink: TResponseSink): TResponse;
var
  PreviousHandler: TGetSocketHandlerEvent;
  StartTick: QWord;
  CurrentMethod: string;
begin
  StartTick := GetTickCount64;
  try
    CurrentMethod := Method;
    Result.Stopped := False;
    Result.URL := URL;
    PreviousHandler := Client.OnGetSocketHandler;
    Client.OnGetSocketHandler := @GRequestGuard.GetSocketHandler;
    Client.AllowRedirect := False;
    Client.RequestBody := Body;
    try
      FollowRedirects(Client, Sink, CurrentMethod, Result.URL, Result.History);
    finally
      Client.RequestBody := nil;
      Client.AllowRedirect := Sink.FFollowRedirects;
      Client.OnGetSocketHandler := PreviousHandler;
    end;
    // FPC returns status 0 when the server closes without a response.
    if Client.ResponseStatusCode <= 0 then
      raise ENetworkError.Create(
        'Network Error: connection closed without a response');
    if (Client.ResponseStatusCode >= 200) and (Client.ResponseStatusCode <= 299) then
      CheckResponseLength(Client, CurrentMethod, Sink.WireBytes);
    Sink.Finish;
  except
    on E: EStopIteration do
      Result.Stopped := True;
    on E: ERequestError do
      raise;
    on E: EDecodeError do
      raise EContentDecodingError.Create('Cannot decode response: ' + E.Message);
    on E: EProxyConfigError do
      raise EProxyError.Create(E.Message);
    on E: ETunnelError do
      raise EProxyError.Create(E.Message);
    on E: ETLSVerificationError do
      raise ECertificateError.Create('TLS certificate verification failed: ' + E.Message);
    on E: Exception do
      raise CreateRequestError(E, GetTickCount64 - StartTick, Client.IOTimeout);
  end;
  Result.StatusCode := Client.ResponseStatusCode;
  Result.FHeaders := Client.ResponseHeaders.Text;
  Result.SetContent(ReadBodyBytes(Sink.Buffered));
  Result.FUnsupportedCoding := Sink.FUnsupportedCoding;
end;

function IsRetryableMethod(const Method: string): Boolean;
begin
  Result := SameText(Method, 'GET') or SameText(Method, 'HEAD') or
            SameText(Method, 'PUT') or SameText(Method, 'DELETE');
end;

{ Retry-After in milliseconds (seconds or an HTTP date), or -1 if absent. }
function RetryAfterMS(const Value: string): Int64;
var
  Seconds: Int64;
  I: Integer;
  When: TDateTime;
begin
  Result := -1;
  if (Value <> '') and (Value[1] in ['0'..'9']) then
  begin
    // Delay-seconds has no size limit on the wire. Saturate before overflow.
    for I := 1 to Length(Value) do
      if not (Value[I] in ['0'..'9']) then
        Exit;
    if not TryStrToInt64(Value, Seconds) or (Seconds > High(Int64) div 1000) then
      Exit(High(Int64));
    Result := Seconds * 1000;
  end
  else if TryParseHTTPDate(Value, When) then
  begin
    Result := MilliSecondsBetween(When, LocalTimeToUniversal(Now));
    if When < LocalTimeToUniversal(Now) then
      Result := 0;
  end;
end;

{ Runs the request, retrying idempotent methods on network errors
  (excluding timeouts and certificate failures), 429, and 503. Waits
  DelayMS, then doubles it, unless the server
  sends Retry-After. A Retry-After longer than the timeout is not waited for:
  the response is returned. Never retries after body bytes reached Sink. }
function RunWithRetries(Client: TFPHTTPClient; const Method, URL: string;
  Body: TStream; Sink: TResponseSink; MaxRetries, DelayMS: Integer;
  AddDefaultEncoding: Boolean = True): TResponse;
var
  Attempt: Integer;
  Wait, Limit, RetryAfter: Int64;
  Retry: Boolean;
  InitialHeaders: string;
begin
  if AddDefaultEncoding and (Client.IndexOfHeader('Accept-Encoding') < 0) then
    Client.AddHeader('Accept-Encoding', DEFAULT_ACCEPT_ENCODING);
  if not IsRetryableMethod(Method) then
    MaxRetries := 0;
  if MaxRetries > 0 then
    InitialHeaders := Client.RequestHeaders.Text;
  Limit := Client.IOTimeout;
  if Limit <= 0 then
    Limit := MAX_RETRY_WAIT_MS;
  Attempt := 0;
  repeat
    Retry := False;
    Wait := Int64(DelayMS) shl Attempt;
    try
      Result := RunRequest(Client, Method, URL, Body, Sink);
      if (Attempt < MaxRetries) and
         ((Result.StatusCode = 429) or (Result.StatusCode = 503)) then
      begin
        Retry := True;
        RetryAfter := RetryAfterMS(Result.HeaderValue('Retry-After'));
        if RetryAfter >= 0 then
        begin
          Wait := RetryAfter;
          Retry := Wait <= Limit;
        end;
      end;
    except
      on E: ENetworkError do
      begin
        if (Attempt >= MaxRetries) or (E is ETimeoutError) or (E is ECertificateError) or
           (Sink.Received > 0) then
          raise;
        Retry := True;
      end;
    end;
    if not Retry then
      Exit;
    // Redirects mutate credentials in place. A retry starts at the original
    // URL, so it must never send headers or cookies from the last hop.
    Client.RequestHeaders.Text := InitialHeaders;
    Client.Cookies.Clear;
    if Wait > 0 then
      Sleep(Wait);
    Inc(Attempt);
  until False;
end;

function ExecuteRequest(Client: TFPHTTPClient; const Method, URL: string;
  Body: TStream; MaxRetries: Integer; RetryDelayMS: Integer): TResponse;
var
  Sink: TResponseSink;
begin
  Sink := TResponseSink.Create(Client, nil, nil, nil);
  try
    Result := RunWithRetries(Client, Method, URL, Body, Sink, MaxRetries,
      RetryDelayMS);
  finally
    Sink.Free;
  end;
end;

function ExecuteRequest(Client: TFPHTTPClient; const Method, URL: string;
  Body, Target: TStream; OnProgress: TProgressProc;
  OnProgressEvent: TProgressEvent; MaxRetries: Integer;
  RetryDelayMS: Integer): TResponse;
var
  Sink: TResponseSink;
begin
  if Target = nil then
    raise ERequestError.Create('Target stream cannot be nil');
  Sink := TResponseSink.Create(Client, Target, OnProgress, OnProgressEvent);
  try
    Result := RunWithRetries(Client, Method, URL, Body, Sink, MaxRetries,
      RetryDelayMS);
  finally
    Sink.Free;
  end;
end;

function ExecutePreparedRequest(Client: TRequestHTTPClient; const Prepared: TPreparedRequest;
  MaxRetries, RetryDelayMS: Integer): TResponse;
var
  Body: TStringStream;
  Sink: TResponseSink;
begin
  ApplyPreparedHeaders(Client, Prepared);
  Body := nil;
  Sink := TResponseSink.Create(Client, nil, nil, nil);
  try
    if Prepared.HasBody then Body := TStringStream.Create(Prepared.Body);
    Result := RunWithRetries(Client, Prepared.Method, Prepared.URL, Body, Sink,
      MaxRetries, RetryDelayMS, False);
  finally
    Body.Free;
    Sink.Free;
  end;
end;

function NewTransport(AllowRedirects: Boolean): TRequestHTTPClient;
begin
  Result := TRequestHTTPClient.Create(nil);
  Result.CABundle := GDefaultCABundle;
  Result.ClientCertificate := GClientCertificate;
  Result.AllowRedirect := AllowRedirects;
  Result.MaxRedirects := GMaxRedirects;
  Result.OnRedirect := @GRequestGuard.HandleRedirect;
  Result.IOTimeout := GDefaultTimeout;
  Result.ConnectTimeout := GConnectTimeout;
  Result.ConfigureProxy(GProxy, GTrustEnv);
end;

function NewClient(const DefaultContentType: string;
  const Headers: array of TKeyValue; AllowRedirects: Boolean): TFPHTTPClient;
begin
  Result := NewTransport(AllowRedirects);
  ApplyRequestHeaders(Result, Headers, False);
  if (DefaultContentType <> '') and not HasHeader(Headers, 'Content-Type') then
    Result.RequestHeaders.Add('Content-Type: ' + DefaultContentType);
  if not HasHeader(Headers, 'User-Agent') then
    Result.RequestHeaders.Add('User-Agent: ' + DEFAULT_USER_AGENT);
end;

function SendStream(const Method, URL: string; Body: TStream;
  const DefaultContentType: string; const Headers: array of TKeyValue;
  const Params: array of TKeyValue; AllowRedirects: Boolean): TResponse;
var
  Client: TFPHTTPClient;
begin
  Client := NewClient(DefaultContentType, Headers, AllowRedirects);
  try
    Result := ExecuteRequest(Client, Method, AppendQueryParams(URL, Params),
      Body, GRetryCount, GRetryDelay);
  finally
    Client.Free;
  end;
end;

function StreamGet(const URL: string; Target: TStream;
  const Headers, Params: array of TKeyValue; OnProgress: TProgressProc;
  OnProgressEvent: TProgressEvent): TResponse;
var
  Client: TFPHTTPClient;
begin
  if Target = nil then
    raise ERequestError.Create('Stream cannot be nil');
  Client := NewClient('', Headers, GAllowRedirects);
  try
    Result := ExecuteRequest(Client, 'GET', AppendQueryParams(URL, Params),
      nil, Target, OnProgress, OnProgressEvent, GRetryCount, GRetryDelay);
  finally
    Client.Free;
  end;
end;

function DownloadFile(const URL, FilePath: string;
  const Headers, Params: array of TKeyValue; OnProgress: TProgressProc;
  OnProgressEvent: TProgressEvent): TResponse;
var
  Download: TDownloadFile;
begin
  Download := TDownloadFile.Create(FilePath);
  try
    Result := StreamGet(URL, Download.Stream, Headers, Params, OnProgress,
      OnProgressEvent);
    if Result.OK then
      Download.Commit;
  finally
    Download.Free;
  end;
end;

function SendText(const Method, URL, Data: string; HasBody: Boolean;
  const DefaultContentType: string; const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TResponse;
var
  Body: TStringStream;
begin
  if HasBody then
    Body := TStringStream.Create(Data)
  else
    Body := nil;
  try
    Result := SendStream(Method, URL, Body, DefaultContentType, Headers, Params,
      GAllowRedirects);
  finally
    Body.Free;
  end;
end;

{ Sends Data with a form content type only when there is a body, matching
  the original Post/Put behavior. }
function SendData(const Method, URL, Data: string;
  const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  if Data <> '' then
    Result := SendText(Method, URL, Data, True, FORM_CONTENT_TYPE, Headers, Params)
  else
    Result := SendText(Method, URL, '', False, '', Headers, Params);
end;

procedure SetTryFailure(var R: TRequestResult; E: Exception);
begin
  R.Success := False;
  R.Error := E.Message;
  R.Response.SetContent('');
  R.Response.FHeaders := '';
  R.Response.URL := '';
  R.Response.History := nil;
  R.Response.StatusCode := 0;
  R.Response.Stopped := False;
end;

{ Multipart }

const
  MimeTypes: array[0..15] of array[0..1] of string = (
    ('.txt', 'text/plain'), ('.html', 'text/html'), ('.htm', 'text/html'),
    ('.css', 'text/css'), ('.csv', 'text/csv'), ('.json', 'application/json'),
    ('.xml', 'application/xml'), ('.pdf', 'application/pdf'),
    ('.zip', 'application/zip'), ('.png', 'image/png'),
    ('.jpg', 'image/jpeg'), ('.jpeg', 'image/jpeg'), ('.gif', 'image/gif'),
    ('.svg', 'image/svg+xml'), ('.webp', 'image/webp'),
    ('.js', 'text/javascript'));

function GuessContentType(const FileName: string): string;
var
  Ext: string;
  I: Integer;
begin
  Ext := LowerCase(ExtractFileExt(FileName));
  for I := Low(MimeTypes) to High(MimeTypes) do
    if MimeTypes[I][0] = Ext then
      Exit(MimeTypes[I][1]);
  Result := 'application/octet-stream';
end;

{ Escapes a name or filename for a Content-Disposition quoted string, as
  browsers do. }
function EscapeDispositionValue(const S: string): string;
begin
  Result := StringReplace(S, '"', '%22', [rfReplaceAll]);
  Result := StringReplace(Result, #13, '%0D', [rfReplaceAll]);
  Result := StringReplace(Result, #10, '%0A', [rfReplaceAll]);
end;

function NewMultipartBoundary: string;
var
  G: TGUID;
begin
  CreateGUID(G);
  Result := '----RequestFP' +
    StringReplace(Copy(GUIDToString(G), 2, 36), '-', '', [rfReplaceAll]);
end;

type
  { One piece of a multipart body: literal text, or an owned file stream. }
  TBodyPart = record
    Text: string;
    Source: TStream;
    Start: Int64;
    Size: Int64;
  end;

  { Read-only body that joins text parts and open files without copying the
    files into memory. Seekable, so FPC can take its Size and rewind it. }
  TMultipartStream = class(TStream)
  private
    FParts: array of TBodyPart;
    FSize: Int64;
    FPosition: Int64;
    procedure AddPart(const AText: string; ASource: TStream; ASize: Int64);
  protected
    function GetSize: Int64; override;
  public
    destructor Destroy; override;
    procedure AddText(const AText: string);
    { Takes ownership of Source. }
    procedure AddFile(Source: TStream);
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

destructor TMultipartStream.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FParts) do
    FParts[I].Source.Free;
  inherited Destroy;
end;

procedure TMultipartStream.AddPart(const AText: string; ASource: TStream;
  ASize: Int64);
var
  N: Integer;
begin
  N := Length(FParts);
  SetLength(FParts, N + 1);
  FParts[N].Text := AText;
  FParts[N].Source := ASource;
  FParts[N].Start := FSize;
  FParts[N].Size := ASize;
  Inc(FSize, ASize);
end;

procedure TMultipartStream.AddText(const AText: string);
begin
  if AText <> '' then
    AddPart(AText, nil, Length(AText));
end;

procedure TMultipartStream.AddFile(Source: TStream);
begin
  AddPart('', Source, Source.Size);
end;

function TMultipartStream.GetSize: Int64;
begin
  Result := FSize;
end;

function TMultipartStream.Read(var Buffer; Count: Longint): Longint;
var
  Dest: PByte;
  I: Integer;
  Offset, N: Int64;
begin
  Result := 0;
  Dest := @Buffer;
  I := 0;
  while (Count > 0) and (FPosition < FSize) do
  begin
    while FPosition >= FParts[I].Start + FParts[I].Size do
      Inc(I);
    Offset := FPosition - FParts[I].Start;
    N := FParts[I].Size - Offset;
    if N > Count then
      N := Count;
    if FParts[I].Source = nil then
      Move(FParts[I].Text[1 + Offset], Dest^, N)
    else
    begin
      FParts[I].Source.Position := Offset;
      N := FParts[I].Source.Read(Dest^, N);
      if N <= 0 then
        Break; // file shrank after the body was built
    end;
    Inc(Dest, N);
    Inc(Result, N);
    Dec(Count, N);
    Inc(FPosition, N);
  end;
end;

function TMultipartStream.Write(const Buffer; Count: Longint): Longint;
begin
  Result := 0;
  raise EStreamError.Create('TMultipartStream is read-only');
end;

function TMultipartStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  case Origin of
    soBeginning: FPosition := Offset;
    soCurrent: FPosition := FPosition + Offset;
    soEnd: FPosition := FSize + Offset;
  end;
  if FPosition < 0 then
    FPosition := 0;
  Result := FPosition;
end;

function BuildMultipartBody(const Fields, Files: array of TKeyValue;
  out ContentType: string): TStream;
const
  CRLF = #13#10;
var
  Boundary, FileName: string;
  Body: TMultipartStream;
  FileStream: TFileStream;
  I: Integer;
begin
  Boundary := NewMultipartBoundary;
  ContentType := 'multipart/form-data; boundary=' + Boundary;
  Body := TMultipartStream.Create;
  try
    for I := 0 to High(Fields) do
      Body.AddText('--' + Boundary + CRLF +
        'Content-Disposition: form-data; name="' +
        EscapeDispositionValue(Fields[I].Key) + '"' + CRLF + CRLF +
        Fields[I].Value + CRLF);

    for I := 0 to High(Files) do
    begin
      FileName := ExtractFileName(Files[I].Value);
      try
        FileStream := TFileStream.Create(Files[I].Value,
          fmOpenRead or fmShareDenyWrite);
      except
        on E: Exception do
          raise ERequestError.Create('Cannot read upload file "' +
            Files[I].Value + '": ' + E.Message);
      end;
      Body.AddText('--' + Boundary + CRLF +
        'Content-Disposition: form-data; name="' +
        EscapeDispositionValue(Files[I].Key) + '"; filename="' +
        EscapeDispositionValue(FileName) + '"' + CRLF +
        'Content-Type: ' + GuessContentType(FileName) + CRLF + CRLF);
      Body.AddFile(FileStream);
      Body.AddText(CRLF);
    end;

    Body.AddText('--' + Boundary + '--' + CRLF);
    Result := Body;
  except
    Body.Free;
    raise;
  end;
end;

{ THttp }

function ClientCertificateFiles(const CertificateFile, KeyFile: string): TClientCertificateFiles;
begin
  if (CertificateFile = '') and (KeyFile <> '') then
    raise ECertificateError.Create('A private key requires a client certificate');
  if (Pos(#0, CertificateFile) > 0) or (Pos(#0, KeyFile) > 0) then
    raise ECertificateError.Create('Invalid client certificate or private key path');
  Result.CertificateFile := CertificateFile;
  if KeyFile = '' then Result.KeyFile := CertificateFile
  else Result.KeyFile := KeyFile;
end;

class procedure THttp.SetClientCertificate(const CertificateFile, KeyFile: string);
begin
  GClientCertificate := ClientCertificateFiles(CertificateFile, KeyFile);
end;

class procedure THttp.SetCABundle(const FilePath: string);
begin
  GDefaultCABundle := FilePath;
end;

class function THttp.GetCABundle: string;
begin
  Result := GDefaultCABundle;
end;

class procedure THttp.SetTimeout(Milliseconds: Integer);
begin
  if Milliseconds < 0 then
    Milliseconds := 0;
  GDefaultTimeout := Milliseconds;
end;

function CheckedRedirectLimit(Limit: Integer): Byte;
begin
  if (Limit < 0) or (Limit > High(Byte)) then
    raise ERequestError.Create('Redirect limit must be between 0 and 255');
  Result := Limit;
end;

class procedure THttp.SetRedirects(AllowRedirects: Boolean; MaxRedirects: Integer);
begin
  GMaxRedirects := CheckedRedirectLimit(MaxRedirects);
  GAllowRedirects := AllowRedirects;
end;

class function THttp.GetAllowRedirects: Boolean;
begin
  Result := GAllowRedirects;
end;

class function THttp.GetMaxRedirects: Integer;
begin
  Result := GMaxRedirects;
end;

class procedure THttp.SetRetry(MaxRetries, BaseDelayMS: Integer);
begin
  if MaxRetries < 0 then
    MaxRetries := 0;
  if BaseDelayMS < 0 then
    BaseDelayMS := 0;
  GRetryCount := MaxRetries;
  GRetryDelay := BaseDelayMS;
end;

class function THttp.GetRetryCount: Integer;
begin
  Result := GRetryCount;
end;

class function THttp.GetRetryDelay: Integer;
begin
  Result := GRetryDelay;
end;

class procedure THttp.SetConnectTimeout(Milliseconds: Integer);
begin
  if Milliseconds < 0 then
    Milliseconds := 0;
  GConnectTimeout := Milliseconds;
end;

class function THttp.GetConnectTimeout: Integer;
begin
  Result := GConnectTimeout;
end;

class procedure THttp.SetTrustEnv(Enabled: Boolean);
begin
  GTrustEnv := Enabled;
end;

class function THttp.GetTrustEnv: Boolean;
begin
  Result := GTrustEnv;
end;

class procedure THttp.SetProxy(const Host: string; Port: Integer;
  const UserName: string; const Password: string);
begin
  ValidateProxy(Host, Port);
  GProxy.Host := Host;
  GProxy.Port := Port;
  GProxy.UserName := UserName;
  GProxy.Password := Password;
end;

class function THttp.GetTimeout: Integer;
begin
  Result := GDefaultTimeout;
end;

class function THttp.Prepare(const Method, URL: string; const Body: string;
  const ContentType: string): TPreparedRequest;
begin
  Result := Prepare(Method, URL, Body, ContentType, [], []);
end;

class function THttp.Prepare(const Method, URL: string;
  const Headers: array of TKeyValue): TPreparedRequest;
begin
  Result := Prepare(Method, URL, Headers, []);
end;

class function THttp.Prepare(const Method, URL: string;
  const Headers, Params: array of TKeyValue): TPreparedRequest;
begin
  Result := Prepare(Method, URL, '', '', Headers, Params);
end;

class function THttp.Prepare(const Method, URL, Body, ContentType: string;
  const Headers, Params: array of TKeyValue): TPreparedRequest;
begin
  Result := BuildPreparedRequest(Method, URL, Body, ContentType, [], Headers, Params, nil);
end;

class function THttp.Send(const Prepared: TPreparedRequest): TResponse;
begin
  Result := Send(Prepared, GAllowRedirects);
end;

class function THttp.Send(const Prepared: TPreparedRequest;
  AllowRedirects: Boolean): TResponse;
var
  Client: TRequestHTTPClient;
begin
  Client := NewTransport(AllowRedirects);
  try
    Result := ExecutePreparedRequest(Client, Prepared, GRetryCount, GRetryDelay);
  finally
    Client.Free;
  end;
end;

class function THttp.TrySend(const Prepared: TPreparedRequest): TRequestResult;
begin
  Result := TrySend(Prepared, GAllowRedirects);
end;

class function THttp.TrySend(const Prepared: TPreparedRequest;
  AllowRedirects: Boolean): TRequestResult;
begin
  try
    Result.Response := Send(Prepared, AllowRedirects);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.Get(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := Get(URL, Headers, Params, GAllowRedirects);
end;

class function THttp.Get(const URL: string; const Headers, Params: array of TKeyValue;
  AllowRedirects: Boolean): TResponse;
begin
  Result := SendStream('GET', URL, nil, '', Headers, Params, AllowRedirects);
end;

class function THttp.Post(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendData('POST', URL, Data, Headers, Params);
end;

class function THttp.Put(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendData('PUT', URL, Data, Headers, Params);
end;

class function THttp.Patch(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendData('PATCH', URL, Data, Headers, Params);
end;

class function THttp.Delete(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendText('DELETE', URL, '', False, '', Headers, Params);
end;

class function THttp.Head(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendText('HEAD', URL, '', False, '', Headers, Params);
end;

class function THttp.PostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendText('POST', URL, JSON, True, 'application/json', Headers, Params);
end;

class function THttp.PostJSON(const URL: string; const JSON: TJSONData;
  const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  if JSON = nil then
    raise ERequestError.Create('JSON data cannot be nil');
  Result := PostJSON(URL, JSON.AsJSON, Headers, Params);
end;

class function THttp.PostForm(const URL: string; const Fields: array of TKeyValue;
  const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
begin
  Result := SendText('POST', URL, EncodeFormFields(Fields), True,
    FORM_CONTENT_TYPE, Headers, Params);
end;

class function THttp.PostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue; const Params: array of TKeyValue): TResponse;
var
  Body: TStream;
  ContentType: string;
begin
  Body := BuildMultipartBody(Fields, Files, ContentType);
  try
    Result := SendStream('POST', URL, Body, ContentType, Headers, Params, GAllowRedirects);
  finally
    Body.Free;
  end;
end;

{ Try* variants: never raise; failures are reported in the result. }

class function THttp.TryGet(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  Result := TryGet(URL, Headers, Params, GAllowRedirects);
end;

class function THttp.TryGet(const URL: string; const Headers, Params: array of TKeyValue;
  AllowRedirects: Boolean): TRequestResult;
begin
  try
    Result.Response := Get(URL, Headers, Params, AllowRedirects);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPost(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := Post(URL, Data, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPut(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := Put(URL, Data, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPatch(const URL: string; const Data: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := Patch(URL, Data, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryDelete(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := Delete(URL, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryHead(const URL: string; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := Head(URL, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPostForm(const URL: string;
  const Fields: array of TKeyValue; const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := PostForm(URL, Fields, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPostJSON(const URL, JSON: string;
  const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := PostJSON(URL, JSON, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPostJSON(const URL: string; const JSON: TJSONData;
  const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := PostJSON(URL, JSON, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue; const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := PostMultipart(URL, Fields, Files, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

{ Short overloads }

class function THttp.Get(const URL: string; AllowRedirects: Boolean): TResponse;
begin
  Result := Get(URL, [], [], AllowRedirects);
end;

class function THttp.TryGet(const URL: string; AllowRedirects: Boolean): TRequestResult;
begin
  Result := TryGet(URL, [], [], AllowRedirects);
end;

class function THttp.Get(const URL: string): TResponse;
begin
  Result := Get(URL, [], []);
end;

class function THttp.Get(const URL: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := Get(URL, Headers, []);
end;

class function THttp.GetWithParams(const URL: string; const Params: array of TKeyValue): TResponse;
begin
  Result := Get(URL, [], Params);
end;

class function THttp.Post(const URL: string; const Data: string): TResponse;
begin
  Result := Post(URL, Data, [], []);
end;

class function THttp.Post(const URL: string; const Data: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := Post(URL, Data, Headers, []);
end;

class function THttp.PostForm(const URL: string; const Fields: array of TKeyValue): TResponse;
begin
  Result := PostForm(URL, Fields, [], []);
end;

class function THttp.PostForm(const URL: string; const Fields: array of TKeyValue; const Headers: array of TKeyValue): TResponse;
begin
  Result := PostForm(URL, Fields, Headers, []);
end;

class function THttp.Put(const URL: string; const Data: string): TResponse;
begin
  Result := Put(URL, Data, [], []);
end;

class function THttp.Put(const URL: string; const Data: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := Put(URL, Data, Headers, []);
end;

class function THttp.Patch(const URL: string; const Data: string): TResponse;
begin
  Result := Patch(URL, Data, [], []);
end;

class function THttp.Patch(const URL: string; const Data: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := Patch(URL, Data, Headers, []);
end;

class function THttp.Delete(const URL: string): TResponse;
begin
  Result := Delete(URL, [], []);
end;

class function THttp.Delete(const URL: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := Delete(URL, Headers, []);
end;

class function THttp.Head(const URL: string): TResponse;
begin
  Result := Head(URL, [], []);
end;

class function THttp.Head(const URL: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := Head(URL, Headers, []);
end;

class function THttp.PostJSON(const URL: string; const JSON: string): TResponse;
begin
  Result := PostJSON(URL, JSON, [], []);
end;

class function THttp.PostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := PostJSON(URL, JSON, Headers, []);
end;

class function THttp.PostJSON(const URL: string; const JSON: TJSONData): TResponse;
begin
  Result := PostJSON(URL, JSON, [], []);
end;

class function THttp.PostJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TResponse;
begin
  Result := PostJSON(URL, JSON, Headers, []);
end;

class function THttp.PostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TResponse;
begin
  Result := PostMultipart(URL, Fields, Files, [], []);
end;

class function THttp.PostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue): TResponse;
begin
  Result := PostMultipart(URL, Fields, Files, Headers, []);
end;

class function THttp.TryGet(const URL: string): TRequestResult;
begin
  Result := TryGet(URL, [], []);
end;

class function THttp.TryGet(const URL: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryGet(URL, Headers, []);
end;

class function THttp.TryGetWithParams(const URL: string; const Params: array of TKeyValue): TRequestResult;
begin
  Result := TryGet(URL, [], Params);
end;

class function THttp.TryPost(const URL: string; const Data: string): TRequestResult;
begin
  Result := TryPost(URL, Data, [], []);
end;

class function THttp.TryPost(const URL: string; const Data: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPost(URL, Data, Headers, []);
end;

class function THttp.TryPostForm(const URL: string; const Fields: array of TKeyValue): TRequestResult;
begin
  Result := TryPostForm(URL, Fields, [], []);
end;

class function THttp.TryPostForm(const URL: string; const Fields: array of TKeyValue; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPostForm(URL, Fields, Headers, []);
end;

class function THttp.TryPostJSON(const URL: string; const JSON: string): TRequestResult;
begin
  Result := TryPostJSON(URL, JSON, [], []);
end;

class function THttp.TryPostJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPostJSON(URL, JSON, Headers, []);
end;

class function THttp.TryPostJSON(const URL: string; const JSON: TJSONData): TRequestResult;
begin
  Result := TryPostJSON(URL, JSON, [], []);
end;

class function THttp.TryPostJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPostJSON(URL, JSON, Headers, []);
end;

class function THttp.TryPut(const URL: string; const Data: string): TRequestResult;
begin
  Result := TryPut(URL, Data, [], []);
end;

class function THttp.TryPut(const URL: string; const Data: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPut(URL, Data, Headers, []);
end;

class function THttp.TryPatch(const URL: string; const Data: string): TRequestResult;
begin
  Result := TryPatch(URL, Data, [], []);
end;

class function THttp.TryPatch(const URL: string; const Data: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPatch(URL, Data, Headers, []);
end;

class function THttp.TryDelete(const URL: string): TRequestResult;
begin
  Result := TryDelete(URL, [], []);
end;

class function THttp.TryDelete(const URL: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryDelete(URL, Headers, []);
end;

class function THttp.TryHead(const URL: string): TRequestResult;
begin
  Result := TryHead(URL, [], []);
end;

class function THttp.TryHead(const URL: string; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryHead(URL, Headers, []);
end;

class function THttp.TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TRequestResult;
begin
  Result := TryPostMultipart(URL, Fields, Files, [], []);
end;

class function THttp.TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue; const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryPostMultipart(URL, Fields, Files, Headers, []);
end;

{ Streaming downloads }

function TryDownloadFile(const URL, FilePath: string;
  const Headers, Params: array of TKeyValue; OnProgress: TProgressProc;
  OnProgressEvent: TProgressEvent): TRequestResult;
begin
  try
    Result.Response := DownloadFile(URL, FilePath, Headers, Params,
      OnProgress, OnProgressEvent);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function TryStreamGet(const URL: string; Target: TStream;
  const Headers, Params: array of TKeyValue; OnProgress: TProgressProc;
  OnProgressEvent: TProgressEvent): TRequestResult;
begin
  try
    Result.Response := StreamGet(URL, Target, Headers, Params, OnProgress,
      OnProgressEvent);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.Download(const URL, FilePath: string): TResponse;
begin
  Result := DownloadFile(URL, FilePath, [], [], nil, nil);
end;

class function THttp.Download(const URL, FilePath: string; OnProgress: TProgressProc): TResponse;
begin
  Result := DownloadFile(URL, FilePath, [], [], OnProgress, nil);
end;

class function THttp.Download(const URL, FilePath: string; OnProgress: TProgressEvent): TResponse;
begin
  Result := DownloadFile(URL, FilePath, [], [], nil, OnProgress);
end;

class function THttp.Download(const URL, FilePath: string; const Headers, Params: array of TKeyValue): TResponse;
begin
  Result := DownloadFile(URL, FilePath, Headers, Params, nil, nil);
end;

class function THttp.Download(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TResponse;
begin
  Result := DownloadFile(URL, FilePath, Headers, Params, OnProgress, nil);
end;

class function THttp.Download(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TResponse;
begin
  Result := DownloadFile(URL, FilePath, Headers, Params, nil, OnProgress);
end;

class function THttp.TryDownload(const URL, FilePath: string): TRequestResult;
begin
  Result := TryDownloadFile(URL, FilePath, [], [], nil, nil);
end;

class function THttp.TryDownload(const URL, FilePath: string; OnProgress: TProgressProc): TRequestResult;
begin
  Result := TryDownloadFile(URL, FilePath, [], [], OnProgress, nil);
end;

class function THttp.TryDownload(const URL, FilePath: string; OnProgress: TProgressEvent): TRequestResult;
begin
  Result := TryDownloadFile(URL, FilePath, [], [], nil, OnProgress);
end;

class function THttp.TryDownload(const URL, FilePath: string; const Headers, Params: array of TKeyValue): TRequestResult;
begin
  Result := TryDownloadFile(URL, FilePath, Headers, Params, nil, nil);
end;

class function THttp.TryDownload(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TRequestResult;
begin
  Result := TryDownloadFile(URL, FilePath, Headers, Params, OnProgress, nil);
end;

class function THttp.TryDownload(const URL, FilePath: string; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TRequestResult;
begin
  Result := TryDownloadFile(URL, FilePath, Headers, Params, nil, OnProgress);
end;

function IterateGet(const URL: string; Target: TBodyIterator): TResponse;
begin
  try
    Result := THttp.GetToStream(URL, Target);
  finally
    Target.Free;
  end;
end;

class function THttp.IterContent(const URL: string; OnChunk: TChunkFunc;
  ChunkSize: Integer): TResponse;
begin
  Result := IterateGet(URL, TBodyIterator.CreateChunks(ChunkSize, OnChunk, nil));
end;

class function THttp.IterContent(const URL: string; OnChunk: TChunkEvent;
  ChunkSize: Integer): TResponse;
begin
  Result := IterateGet(URL, TBodyIterator.CreateChunks(ChunkSize, nil, OnChunk));
end;

class function THttp.IterLines(const URL: string; OnLine: TLineFunc;
  MaxLineBytes: Integer): TResponse;
begin
  Result := IterateGet(URL, TBodyIterator.CreateLines(MaxLineBytes, OnLine, nil));
end;

class function THttp.IterLines(const URL: string; OnLine: TLineEvent;
  MaxLineBytes: Integer): TResponse;
begin
  Result := IterateGet(URL, TBodyIterator.CreateLines(MaxLineBytes, nil, OnLine));
end;

class function THttp.GetToStream(const URL: string; Stream: TStream): TResponse;
begin
  Result := StreamGet(URL, Stream, [], [], nil, nil);
end;

class function THttp.GetToStream(const URL: string; Stream: TStream; OnProgress: TProgressProc): TResponse;
begin
  Result := StreamGet(URL, Stream, [], [], OnProgress, nil);
end;

class function THttp.GetToStream(const URL: string; Stream: TStream; OnProgress: TProgressEvent): TResponse;
begin
  Result := StreamGet(URL, Stream, [], [], nil, OnProgress);
end;

class function THttp.GetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue): TResponse;
begin
  Result := StreamGet(URL, Stream, Headers, Params, nil, nil);
end;

class function THttp.GetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TResponse;
begin
  Result := StreamGet(URL, Stream, Headers, Params, OnProgress, nil);
end;

class function THttp.GetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TResponse;
begin
  Result := StreamGet(URL, Stream, Headers, Params, nil, OnProgress);
end;

class function THttp.TryGetToStream(const URL: string; Stream: TStream): TRequestResult;
begin
  Result := TryStreamGet(URL, Stream, [], [], nil, nil);
end;

class function THttp.TryGetToStream(const URL: string; Stream: TStream; OnProgress: TProgressProc): TRequestResult;
begin
  Result := TryStreamGet(URL, Stream, [], [], OnProgress, nil);
end;

class function THttp.TryGetToStream(const URL: string; Stream: TStream; OnProgress: TProgressEvent): TRequestResult;
begin
  Result := TryStreamGet(URL, Stream, [], [], nil, OnProgress);
end;

class function THttp.TryGetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue): TRequestResult;
begin
  Result := TryStreamGet(URL, Stream, Headers, Params, nil, nil);
end;

class function THttp.TryGetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressProc): TRequestResult;
begin
  Result := TryStreamGet(URL, Stream, Headers, Params, OnProgress, nil);
end;

class function THttp.TryGetToStream(const URL: string; Stream: TStream; const Headers, Params: array of TKeyValue; OnProgress: TProgressEvent): TRequestResult;
begin
  Result := TryStreamGet(URL, Stream, Headers, Params, nil, OnProgress);
end;

{ PUT/PATCH JSON }

function SendJSON(const Method, URL: string; const JSON: string;
  const Headers: array of TKeyValue): TResponse;
begin
  Result := SendText(Method, URL, JSON, True, 'application/json', Headers, []);
end;

function SendJSONData(const Method, URL: string; JSON: TJSONData;
  const Headers: array of TKeyValue): TResponse;
begin
  if JSON = nil then
    raise ERequestError.Create('JSON data cannot be nil');
  Result := SendJSON(Method, URL, JSON.AsJSON, Headers);
end;

function TrySendJSON(const Method, URL: string; const JSON: string;
  JSONData: TJSONData; UseData: Boolean): TRequestResult;
begin
  try
    if UseData then
      Result.Response := SendJSONData(Method, URL, JSONData, [])
    else
      Result.Response := SendJSON(Method, URL, JSON, []);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

class function THttp.PutJSON(const URL: string; const JSON: string): TResponse;
begin
  Result := SendJSON('PUT', URL, JSON, []);
end;

class function THttp.PutJSON(const URL: string; const JSON: TJSONData): TResponse;
begin
  Result := SendJSONData('PUT', URL, JSON, []);
end;

class function THttp.PutJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := SendJSON('PUT', URL, JSON, Headers);
end;

class function THttp.PutJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TResponse;
begin
  Result := SendJSONData('PUT', URL, JSON, Headers);
end;

class function THttp.PatchJSON(const URL: string; const JSON: string): TResponse;
begin
  Result := SendJSON('PATCH', URL, JSON, []);
end;

class function THttp.PatchJSON(const URL: string; const JSON: TJSONData): TResponse;
begin
  Result := SendJSONData('PATCH', URL, JSON, []);
end;

class function THttp.PatchJSON(const URL: string; const JSON: string; const Headers: array of TKeyValue): TResponse;
begin
  Result := SendJSON('PATCH', URL, JSON, Headers);
end;

class function THttp.PatchJSON(const URL: string; const JSON: TJSONData; const Headers: array of TKeyValue): TResponse;
begin
  Result := SendJSONData('PATCH', URL, JSON, Headers);
end;

class function THttp.TryPutJSON(const URL: string; const JSON: string): TRequestResult;
begin
  Result := TrySendJSON('PUT', URL, JSON, nil, False);
end;

class function THttp.TryPutJSON(const URL: string; const JSON: TJSONData): TRequestResult;
begin
  Result := TrySendJSON('PUT', URL, '', JSON, True);
end;

class function THttp.TryPatchJSON(const URL: string; const JSON: string): TRequestResult;
begin
  Result := TrySendJSON('PATCH', URL, JSON, nil, False);
end;

class function THttp.TryPatchJSON(const URL: string; const JSON: TJSONData): TRequestResult;
begin
  Result := TrySendJSON('PATCH', URL, '', JSON, True);
end;

initialization
  GRequestGuard := TRequestGuard.Create;
  { OpenSSL loads lazily on the first HTTPS request. Only pick the
    library names here so FPC's own loader finds OpenSSL 3 as well. }
  {$IF DEFINED(WINDOWS) AND DEFINED(LEGACY_OPENSSL_LOADER)}
  ConfigureOpenSSL3LibraryNames;
  {$ENDIF}
  {$IF DEFINED(UNIX) AND DEFINED(LEGACY_OPENSSL_LOADER)}
  ConfigureOpenSSL3Versions;
  {$ENDIF}
  {$IFDEF DARWIN}
  ConfigureDarwinOpenSSLPath;
  {$ENDIF}

finalization
  // OpenSSL cleanup is handled by opensslsockets unit
  FreeAndNil(GRequestGuard);

end.
