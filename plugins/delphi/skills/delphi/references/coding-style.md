# Coding Style — rationale and examples

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand. The rules are in SKILL.md §2; this file
shows the patterns behind them. The same material, written for people, is the
[Delphi Style Guide](https://github.com/omonien/DelphiStandards/blob/master/Delphi%20Style%20Guide%20EN.md).

## 1. Freeing objects and handling errors

One object:

```pascal
LObject := TObject.Create;
try
  // use object
finally
  FreeAndNil(LObject);
end;
```

Several objects — `nil` first, so the single `finally` is safe wherever a constructor fails:

```pascal
LQuery := nil;
LList := nil;
try
  LQuery := TFDQuery.Create(nil);
  LList := TObjectList<TObject>.Create(True);
  // use objects
finally
  FreeAndNil(LQuery);
  FreeAndNil(LList);
end;
```

`FreeAndNil` instead of `.Free`: a stale reference then fails immediately at the next use instead of working on
freed memory.

Catch what you can handle, most specific class first, and re-raise with a bare `raise;`:

```pascal
try
  RiskyOperation;
except
  on E: ESpecificException do
  begin
    LogError(E.Message);
    raise;
  end;
end;
```

An empty `except` block hides the defect it swallows. The one accepted case is code that must not fail itself — a
logger, an exception handler, `finalization` — and it says so:

```pascal
procedure LogException(const E: Exception);
begin
  try
    WriteToLogFile(E.Message);
  except
    // Deliberately ignored: logging must never raise. Fallback: OutputDebugString.
  end;
end;
```

## 2. Variables and scope

- Prefixes carry the scope (`L` local, `F` field, `A` parameter, `G` global), never the type.
- Loop counters are the exception: `i`, `j`, `k`, lower case, no prefix.
- Globals in the `interface` section are to be avoided. A `G…` variable in the `implementation` section is fine
  for unit-internal state such as a singleton instance: it is invisible outside the unit.

```pascal
implementation

var
  GServiceInstance: TMyService;   // unit-internal singleton
```

Inline variables (Delphi 10.3+) keep declaration and first use together and let the compiler infer the type:

```pascal
for var i := 0 to LCustomers.Count - 1 do
begin
  var LCustomer := LCustomers[i];
  Process(LCustomer);
end;
```

## 3. Choosing a collection

| Criterion | `TArray<T>` | `TList<T>` | `TObjectList<T>` |
|---|---|---|---|
| Size changes | rarely (`SetLength`) | often (`Add`/`Delete`) | often (`Add`/`Delete`) |
| Content | any type | value types, records, strings | objects |
| Ownership | – | – | yes, with `Create(True)` |
| Memory management | automatic | free the list | free the list, it frees the objects |
| Typical use | return values, fixed-size data | growing lists | object collections |

`TArray<T>` as a return type needs no cleanup by the caller — prefer it over handing out a list the caller must
free.

## 4. Record, sealed class or class

| Aspect | Record | `class sealed` | Class |
|---|---|---|---|
| Purpose | data structure | utility functions | object with state |
| Instances | value semantics | none (`class` methods only) | reference semantics |
| Inheritance | no | no | yes |
| Field prefix | none (fields are public) | – | `F` (fields are private) |
| Example | `TPoint`, `TStackFrameInfo` | `TPathUtils` | `TCustomer` |

```pascal
type
  TStackFrameInfo = record
    ModuleName: string;
    Line: Integer;
  end;

  TPathUtils = class sealed
    class function FileExists(const APath: string): Boolean;
  end;
```

`sealed` documents the intent ("no instances, no descendants") and stops meaningless inheritance.

### Class and record helpers

```pascal
type
  TStringListHelper = class helper for TStringList
    procedure SaveToFileUTF8(const AFileName: string);
  end;
```

- Name: `T<TypeName>Helper`. A utility class is not a helper — `TFileUtils`, not `TFileHelper`.
- Only one helper per type is active in a scope; the nearest one wins. Keep helpers few and well known.
- Helpers add methods, not fields.
- A helper sees `protected` and `public` members of the extended type. `private` and `strict private` members are
  out of reach since Delphi 10.1 Berlin (E2003 "Undeclared identifier"). `with Self do` still compiles as a
  loophole on current compilers; do not build on it. Verified with Delphi 13.

## 5. Properties and events

Add a getter or setter only when it does something. Make them `protected` when descendants should be able to
override them:

```pascal
type
  TMyClass = class
  private
    FName: string;
    FAge: Integer;
  protected
    procedure SetName(const AValue: string); virtual;
  public
    property Name: string read FName write SetName;
    property Age: Integer read FAge write FAge;
  end;
```

Event handlers stay thin and delegate, so the logic can be called and tested without the control:

```pascal
procedure TFormLogin.ButtonLoginClick(Sender: TObject);
begin
  DoLogin;
end;
```

## 6. Anonymous methods

Anonymous methods fit `reference to` types — `TProc`, `TFunc<T>`, `TPredicate<T>`, `TThread.Queue`,
`TTask.Run`:

```pascal
TThread.Queue(nil,
  procedure
  begin
    LabelStatus.Caption := scDone;
  end);

LActive := FindItem<TCustomer>(LCustomers,
  function(ACustomer: TCustomer): Boolean
  begin
    Result := ACustomer.IsActive;
  end);
```

They do **not** fit `of object` event types. This does not compile (E2010 Incompatible types: 'TNotifyEvent' and
'Procedure'), because `TNotifyEvent` is a method pointer:

```pascal
ButtonRun.OnClick := procedure(Sender: TObject)   // E2010
  begin
    ShowMessage('clicked');
  end;
```

Give the event a real method instead. Verified with Delphi 13.

## 7. Multiline strings (Delphi 12+)

```pascal
const
  scCustomerQuery = '''
    SELECT c.id, c.name, o.order_date
    FROM customers c
    LEFT JOIN orders o ON c.id = o.customer_id
    ORDER BY c.name
    ''';
```

Opening and closing `'''` stand on their own lines. The indentation of the closing delimiter is removed from every
line, and the line break before it is not part of the string.

## 8. Documentation comments

Minimum is a `<summary>` on every public element. Add the other tags where they carry information:

```pascal
/// <summary>
/// Calculates the distance between two points.
/// </summary>
/// <param name="APoint1">First point</param>
/// <param name="APoint2">Second point</param>
/// <returns>Distance in the unit of the input coordinates</returns>
/// <exception cref="EArgumentException">Raised when a coordinate is NaN.</exception>
function CalculateDistance(const APoint1, APoint2: TPoint): Double;
```

A comment explains context and the reason for a decision. A comment that repeats the identifier
(`/// Gets the name` on `GetName`) is noise — write what the reader cannot see in the signature.

## 9. Unit structure

```pascal
unit Customer.Manager;

interface

uses
  // RTL
  System.SysUtils, System.Classes, System.Generics.Collections,
  // Data access
  FireDAC.Comp.Client,
  // Own units
  Customer.Types;

type
  TCustomerManager = class
  private
    FCustomers: TObjectList<TCustomer>;
  public
    constructor Create;
    destructor Destroy; override;
    function FindCustomer(const AID: Integer): TCustomer;
  end;

implementation

uses
  System.StrUtils;   // needed by the implementation only

{ TCustomerManager }

constructor TCustomerManager.Create;
begin
  inherited Create;
  FCustomers := TObjectList<TCustomer>.Create(True);
end;

destructor TCustomerManager.Destroy;
begin
  FreeAndNil(FCustomers);
  inherited;
end;
```

Visibility order inside a class: `private`, `protected`, `public`, `published`. `initialization` / `finalization`
only when the unit really needs them.
