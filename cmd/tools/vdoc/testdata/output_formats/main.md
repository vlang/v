# module main


## Contents
- [Constants](#constants)
- [abc](#abc)
- [def](#def)
- [xyz](#xyz)
- [MyXMLDocument.abc](#myxmldocumentabc)
- [MyXMLDocument.from_file](#myxmldocumentfrom_file)
- [MyXMLDocument.from_text](#myxmldocumentfrom_text)
- [MyXMLDocument](#myxmldocument)
  - [MyXMLDocument.instance_from_file](#myxmldocumentinstance_from_file)
  - [MyXMLDocument.instance_from_text](#myxmldocumentinstance_from_text)
  - [MyXMLDocument.instance_abc](#myxmldocumentinstance_abc)
  - [MyXMLDocument.instance_void](#myxmldocumentinstance_void)
  - [MyXMLDocument.instance_int](#myxmldocumentinstance_int)
  - [MyXMLDocument.instance_result](#myxmldocumentinstance_result)
  - [MyXMLDocument.instance_option](#myxmldocumentinstance_option)

## Constants
```v
const omega = 3 // should be first
```

[[Return to contents]](#contents)

```v
const alpha = 5 // should be in the middle
```

[[Return to contents]](#contents)

```v
const beta = 2 // should be at the end
```

[[Return to contents]](#contents)

## abc
```v
fn abc()
```

abc - should be last

[[Return to contents]](#contents)

## def
```v
fn def()
```

def - should be first

[[Return to contents]](#contents)

## xyz
```v
fn xyz()
```

xyz - should be in the middle a small script <script>console.log('hello');</script> bold text <b>bold</b> end underlined text <u>underline</u> end a link [main v repo](https://github.com/vlang/v)

[[Return to contents]](#contents)

## MyXMLDocument.abc
```v
fn MyXMLDocument.abc(text string) ?(string, int)
```

MyXMLDocument.abc does something too... I just do not know what.

[[Return to contents]](#contents)

## MyXMLDocument.from_file
```v
fn MyXMLDocument.from_file(path string) !MyXMLDocument
```

MyXMLDocument.from_text processes the file path, and returns an error

[[Return to contents]](#contents)

## MyXMLDocument.from_text
```v
fn MyXMLDocument.from_text(text string) ?MyXMLDocument
```

MyXMLDocument.from_text processes text and produces none

[[Return to contents]](#contents)

## MyXMLDocument
```v
struct MyXMLDocument {
	path string
}
```

MyXMLDocument is here just to test the different combinations of methods/output types

[[Return to contents]](#contents)

## MyXMLDocument.instance_from_file
```v
fn (x &MyXMLDocument) instance_from_file(path string) !MyXMLDocument
```

instance_from_file does stuff with path

[[Return to contents]](#contents)

## MyXMLDocument.instance_from_text
```v
fn (x &MyXMLDocument) instance_from_text(text string) ?MyXMLDocument
```

instance_from_text does stuff with text

[[Return to contents]](#contents)

## MyXMLDocument.instance_abc
```v
fn (x &MyXMLDocument) instance_abc(text string) ?(string, int)
```

instance_abc does stuff too

[[Return to contents]](#contents)

## MyXMLDocument.instance_void
```v
fn (x &MyXMLDocument) instance_void()
```

instance_void does stuff too

[[Return to contents]](#contents)

## MyXMLDocument.instance_int
```v
fn (x &MyXMLDocument) instance_int() int
```

instance_int does stuff too

[[Return to contents]](#contents)

## MyXMLDocument.instance_result
```v
fn (x &MyXMLDocument) instance_result() !
```

instance_error does stuff too

[[Return to contents]](#contents)

## MyXMLDocument.instance_option
```v
fn (x &MyXMLDocument) instance_option() ?
```

instance_option does stuff too

[[Return to contents]](#contents)

#### Powered by vdoc.
