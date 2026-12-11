/// DEFLATE as a measure of size: how many bytes text takes once compressed.
module DotnetMetrics.Deflate

open System.IO
open System.IO.Compression
open System.Text

let utf8Size (text: string) = Encoding.UTF8.GetByteCount text

/// The raw DEFLATE size of text as UTF-8 at the smallest-size level: no header
/// or checksum, so the size is the text's alone.
let compressedSize (text: string) =
    let bytes = Encoding.UTF8.GetBytes text
    use out = new MemoryStream ()
    do
        use deflate = new DeflateStream (out, CompressionLevel.SmallestSize, true)
        deflate.Write (bytes, 0, bytes.Length)
    int out.Length
