/// DEFLATE as a measure of size: how many bytes text takes once compressed.
module DotnetMetrics.Deflate

open System
open System.Buffers
open System.IO
open System.IO.Compression
open System.Text

let utf8Size (text: string) = Encoding.UTF8.GetByteCount text

let utf8 (text: string) = Encoding.UTF8.GetBytes text

/// Counts what is written and keeps none of it.
type private Counter () =
    inherit Stream ()
    member val Written = 0L with get, set
    override _.CanRead = false
    override _.CanSeek = false
    override _.CanWrite = true
    override this.Length = this.Written
    override this.Position with get () = this.Written and set _ = raise (NotSupportedException ())
    override _.Flush () = ()
    override _.Read (_, _, _) = raise (NotSupportedException ())
    override _.Seek (_, _) = raise (NotSupportedException ())
    override _.SetLength _ = raise (NotSupportedException ())
    override this.Write (_: byte array, _: int, count: int) = this.Written <- this.Written + int64 count
    override this.Write (span: ReadOnlySpan<byte>) = this.Written <- this.Written + int64 span.Length

let private sizeOfSpan (bytes: ReadOnlySpan<byte>) =
    let out = new Counter ()
    do
        use deflate = new DeflateStream (out, CompressionLevel.SmallestSize, true)
        deflate.Write bytes
    int out.Written

/// The raw DEFLATE size of UTF-8 bytes at the smallest-size level: no header
/// or checksum, so the size is the bytes' alone.
let bytesCompressedSize (bytes: byte array) = sizeOfSpan (ReadOnlySpan bytes)

/// The raw DEFLATE size of text as UTF-8, as bytesCompressedSize measures it.
let compressedSize (text: string) = bytesCompressedSize (utf8 text)

/// The compressed size of a, a space and b, all UTF-8.
let joinedCompressedSize (a: byte array) (b: byte array) =
    let n = a.Length + 1 + b.Length
    let buffer = ArrayPool<byte>.Shared.Rent n
    try
        a.CopyTo (buffer, 0)
        buffer[a.Length] <- byte ' '
        b.CopyTo (buffer, a.Length + 1)
        sizeOfSpan (ReadOnlySpan (buffer, 0, n))
    finally
        ArrayPool<byte>.Shared.Return buffer
