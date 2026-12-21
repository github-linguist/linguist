## Reading: the whole text at once, or chunks of it. A byte order mark (U+FEFF) at the start of the text is dropped.

import Errors from "errors"
import Scan from "scan"

export Scan.Reader
export Scan.Feed
export Scan.Located

def new(separator: String, offset: Int, line: Int, offsets: Bool) -> Result[Scan.Reader]
  byte = try Scan.separator_byte(separator)
  try number("the offset", offset, 0)
  try number("the line", line, 1)
  ok(Scan.start_at(byte, offset, line, offsets))
end

## Checks that `value`, an offset, a line or a row number, is from `lowest` to 2^53, so that counting rows from it cannot
## overflow.
def number(name: String, value: Int, lowest: Int) -> Result[Void]
  return Errors.invalid("#{name} must be from #{lowest} to #{MAX_NUMBER}") if value < lowest or value > MAX_NUMBER

  ok()
end

## The rows that the chunk finishes, and where each starts. A row may stop in the middle of a chunk and go on in the next.
def feed(reader: Scan.Reader, chunk: String) -> Result[Scan.Feed]
  return Scan.feed(reader, chunk, false) if reader.started

  return ok(Scan.Feed(reader: reader, rows: [], offsets: [])) if chunk.empty?

  return Scan.feed(Scan.skip(reader, MARK_BYTES), unmarked(chunk), false) if marked?(chunk)

  Scan.feed(reader, chunk, false)
end

## The last row, which may have no line break, once the text is over. It starts at the resume offset of the reader.
def finish(reader: Scan.Reader) -> Result[List[List[String]]]
  done = try Scan.feed(reader, "", true)
  ok(done.rows)
end

## Every row of the text.
def parse(text: String, separator: String) -> Result[List[List[String]]]
  byte = try Scan.separator_byte(separator)
  done = try Scan.feed(Scan.start(byte), unmarked(text), true)
  ok(done.rows)
end

## Every row of the text with the offset where it starts, from the start of the input, byte order mark included.
def parse_offsets(text: String, separator: String) -> Result[List[Scan.Located]]
  byte = try Scan.separator_byte(separator)
  reader = Scan.start_at(byte, 0, 1, true)
  if marked?(text)
    reader = Scan.skip(reader, MARK_BYTES)
  end

  done = try Scan.feed(reader, unmarked(text), true)
  located: List[Scan.Located] = []
  for index in 0...done.rows.size
    located = located.push(Scan.Located(offset: done.offsets[index], fields: done.rows[index]))
  end

  ok(located)
end

private

MARK = 65279
MARK_BYTES = 3

# 2^53: past it a number is not an offset, a line or a row of a file, and adding to it could overflow.
MAX_NUMBER = 9007199254740992

def marked?(text: String) -> Bool = text.start_with?(String.from_code(MARK))

def unmarked(text: String) -> String
  return text.slice(1, text.length - 1) if marked?(text)

  text
end
