# tic-tac-toe.fs

This is an implementation of a tic-tac-toe program in F#. See [goldenstein64/tic-tac-toe.spec](https://github.com/goldenstein64/tic-tac-toe.spec) for the design specification.

## Usage

```bash
dotnet run --project=App
```

## Building

```bash
dotnet build --configuration=Release
# output can be found in ./App/bin/Release/net8.0
```

## Testing

```bash
dotnet test
```

## Publishing

```bash
# publish core
dotnet publish Lib

# publish console
dotnet publish App
```