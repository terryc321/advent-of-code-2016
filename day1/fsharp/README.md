
# puzzle

with functional approach if we keep recording new positions in a list 

we will also have a lot more arguments being passed around

so if we use a record , that handle 






# build



```
dotnet build -c Release -p:PlatformTarget=x64
```


```
<PropertyGroup>
  <OutputType>Exe</OutputType>
  <TargetFramework>net10.0</TargetFramework>
  <PlatformTarget>x64</PlatformTarget>
  <!-- Optional: lock architecture for native interop (e.g. Raylib / P/Invoke) -->
  <Prefer32Bit>false</Prefer32Bit>
</PropertyGroup>
```

