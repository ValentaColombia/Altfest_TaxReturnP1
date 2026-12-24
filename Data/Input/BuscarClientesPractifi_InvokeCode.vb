' =====================================================================
'  MATCH DE NOMBRES: TRACKER (filtrado) -> PRACTIFI   (1 contra N)
'  Sin IA ni servicios externos. Compatible con Option Strict On.
'  Tipos totalmente calificados: no requiere Imports extra.
'
'  ARGUMENTOS (Invoke Code -> Edit Arguments):
'    in_dtTracker             In      DataTable  tracker ya filtrado (lista 1, no se modifica)
'    in_ColNombreTracker      In      String     ej. "Full Name"
'    in_ColIndexTracker       In      String     ej. "Index"
'    in_dtPractifi            In      DataTable  reporte de Practifi (lista 2, no se modifica)
'    in_ColEntidad            In      String     ej. "Entity Name"
'    in_ColPersona            In      String     ej. "Person: Full Name"
'    in_ColIndexPractifi      In      String     ej. "Index"
'    in_Apodos                In      String     "bob=robert;billy=william;..."
'    in_PalabrasIgnorar       In      String     "and;dr;jr;ii;llc;trust;..."
'    out_dtResultado          Out     DataTable  una sola tabla con todo el resultado
'
'  out_dtResultado (una fila por cada pareja cliente <-> fila de Practifi,
'  mas una fila por cada cliente del tracker sin match), en el orden del tracker:
'    Tracker_Index      (mismo tipo que la columna Index del tracker)
'    Tracker_FullName   (String)
'    Practifi_Index     (mismo tipo que la columna Index de Practifi; DBNull si SIN MATCH)
'    Practifi_Entidad   (String, "" si SIN MATCH)
'    Practifi_Persona   (String, "" si SIN MATCH)
'    Puntaje            (Double, 0 si SIN MATCH)
'    Clasificacion      (String) COINCIDE (>=90) / REVISAR (75-89.99) / SIN MATCH
'
'  - Un cliente puede tener varias filas en Practifi (hogar con varias personas,
'    varias declaraciones, o hogar dividido en dos entidades >= 90): sale una fila por cada una.
'  - Cada entidad de Practifi se asigna a UN solo cliente (el de mayor puntaje),
'    para no escribirle dos fechas distintas.
'
'  REGLA: un candidato solo es valido si coincide al menos un APELLIDO
'  (texto antes de la coma en Full Name) y al menos un NOMBRE DE PILA
'  (texto despues de la coma). Luego se puntua con 0.6*TokenSet + 0.4*TokenSort.
' =====================================================================

' ---------- 0. Configuracion ----------
Dim apodos As New System.Collections.Generic.Dictionary(Of String, String)
If Not String.IsNullOrWhiteSpace(in_Apodos) Then
    For Each par As String In in_Apodos.Split(New Char() {";"c}, System.StringSplitOptions.RemoveEmptyEntries)
        Dim kv As String() = par.Split("="c)
        If kv.Length = 2 Then apodos(kv(0).Trim().ToLowerInvariant()) = kv(1).Trim().ToLowerInvariant()
    Next
End If
Dim ignorar As New System.Collections.Generic.HashSet(Of String)
If Not String.IsNullOrWhiteSpace(in_PalabrasIgnorar) Then
    For Each w As String In in_PalabrasIgnorar.Split(New Char() {";"c}, System.StringSplitOptions.RemoveEmptyEntries)
        ignorar.Add(w.Trim().ToLowerInvariant())
    Next
End If

' ---------- 1. Normalizacion y tokens ----------
Dim normalizar As System.Func(Of String, String) = Function(texto As String) As String
    If texto Is Nothing Then Return ""
    Dim descompuesto As String = texto.ToLowerInvariant().Normalize(System.Text.NormalizationForm.FormD)
    Dim sb As New System.Text.StringBuilder(descompuesto.Length)
    For Each c As Char In descompuesto
        If System.Globalization.CharUnicodeInfo.GetUnicodeCategory(c) = System.Globalization.UnicodeCategory.NonSpacingMark Then Continue For
        If Char.IsLetterOrDigit(c) Then
            sb.Append(c)
        Else
            sb.Append(" "c)
        End If
    Next
    Return String.Join(" ", sb.ToString().Split(New Char() {" "c}, System.StringSplitOptions.RemoveEmptyEntries))
End Function

' Tokens utiles: sin palabras ignoradas, sin letras sueltas, con apodos traducidos
Dim tokensUtiles As System.Func(Of String, System.Collections.Generic.List(Of String)) = Function(texto As String) As System.Collections.Generic.List(Of String)
    Dim lista As New System.Collections.Generic.List(Of String)
    For Each w As String In normalizar(texto).Split(New Char() {" "c}, System.StringSplitOptions.RemoveEmptyEntries)
        If w.Length < 2 OrElse ignorar.Contains(w) Then Continue For
        If apodos.ContainsKey(w) Then
            lista.Add(apodos(w))
        Else
            lista.Add(w)
        End If
    Next
    Return lista
End Function

' ---------- 2. Metricas (validadas contra RapidFuzz) ----------
Dim tokenizar As System.Func(Of String, String()) = Function(t As String) As String()
    Return t.Split(New Char() {" "c}, System.StringSplitOptions.RemoveEmptyEntries)
End Function

Dim lcs As System.Func(Of String, String, Integer) = Function(a As String, b As String) As Integer
    If a.Length = 0 OrElse b.Length = 0 Then Return 0
    Dim prev(b.Length) As Integer
    Dim curr(b.Length) As Integer
    For i As Integer = 1 To a.Length
        For j As Integer = 1 To b.Length
            If a(i - 1) = b(j - 1) Then
                curr(j) = prev(j - 1) + 1
            Else
                curr(j) = System.Math.Max(prev(j), curr(j - 1))
            End If
        Next
        Dim tmp As Integer() = prev
        prev = curr
        curr = tmp
    Next
    Return prev(b.Length)
End Function

Dim ratio As System.Func(Of String, String, Double) = Function(a As String, b As String) As Double
    Dim total As Integer = a.Length + b.Length
    If total = 0 Then Return 100.0
    Return 200.0 * lcs(a, b) / total
End Function

Dim ordenarTokens As System.Func(Of String, String) = Function(t As String) As String
    Dim tk As String() = tokenizar(t)
    System.Array.Sort(tk, System.StringComparer.Ordinal)
    Return String.Join(" ", tk)
End Function

Dim tokenSet As System.Func(Of String, String, Double) = Function(a As String, b As String) As Double
    Dim setA As New System.Collections.Generic.HashSet(Of String)(tokenizar(a))
    Dim setB As New System.Collections.Generic.HashSet(Of String)(tokenizar(b))
    If setA.Count = 0 OrElse setB.Count = 0 Then Return 0.0
    Dim inter As New System.Collections.Generic.List(Of String)
    Dim soloA As New System.Collections.Generic.List(Of String)
    Dim soloB As New System.Collections.Generic.List(Of String)
    For Each t As String In setA
        If setB.Contains(t) Then
            inter.Add(t)
        Else
            soloA.Add(t)
        End If
    Next
    For Each t As String In setB
        If Not setA.Contains(t) Then soloB.Add(t)
    Next
    If inter.Count > 0 AndAlso (soloA.Count = 0 OrElse soloB.Count = 0) Then Return 100.0
    inter.Sort(System.StringComparer.Ordinal)
    soloA.Sort(System.StringComparer.Ordinal)
    soloB.Sort(System.StringComparer.Ordinal)
    Dim t0 As String = String.Join(" ", inter)
    Dim t1 As String = (t0 & " " & String.Join(" ", soloA)).Trim()
    Dim t2 As String = (t0 & " " & String.Join(" ", soloB)).Trim()
    Return System.Math.Max(ratio(t0, t1), System.Math.Max(ratio(t0, t2), ratio(t1, t2)))
End Function

Dim jaroWinkler As System.Func(Of String, String, Double) = Function(s1 As String, s2 As String) As Double
    If s1.Length = 0 AndAlso s2.Length = 0 Then Return 100.0
    If s1.Length = 0 OrElse s2.Length = 0 Then Return 0.0
    Dim rango As Integer = System.Math.Max(0, System.Math.Max(s1.Length, s2.Length) \ 2 - 1)
    Dim m1(s1.Length - 1) As Boolean
    Dim m2(s2.Length - 1) As Boolean
    Dim coinc As Integer = 0
    For i As Integer = 0 To s1.Length - 1
        Dim ini As Integer = System.Math.Max(0, i - rango)
        Dim fin As Integer = System.Math.Min(i + rango + 1, s2.Length)
        For j As Integer = ini To fin - 1
            If Not m2(j) AndAlso s1(i) = s2(j) Then
                m1(i) = True
                m2(j) = True
                coinc += 1
                Exit For
            End If
        Next
    Next
    If coinc = 0 Then Return 0.0
    Dim trans As Integer = 0
    Dim k As Integer = 0
    For i As Integer = 0 To s1.Length - 1
        If m1(i) Then
            While Not m2(k)
                k += 1
            End While
            If s1(i) <> s2(k) Then trans += 1
            k += 1
        End If
    Next
    Dim m As Double = coinc
    Dim jaro As Double = (m / s1.Length + m / s2.Length + (m - (trans \ 2)) / m) / 3.0
    Dim prefijo As Integer = 0
    While prefijo < System.Math.Min(4, System.Math.Min(s1.Length, s2.Length)) AndAlso s1(prefijo) = s2(prefijo)
        prefijo += 1
    End While
    If jaro > 0.7 Then jaro = jaro + prefijo * 0.1 * (1.0 - jaro)
    Return 100.0 * jaro
End Function

' Dos palabras "son la misma": iguales, o tipeo leve (Lilliana/Lillianna, Elysa/Elyse)
Dim mismaPalabra As System.Func(Of String, String, Boolean) = Function(a As String, b As String) As Boolean
    If a = b Then Return True
    If System.Math.Min(a.Length, b.Length) < 4 Then Return False
    If System.Math.Abs(a.Length - b.Length) > 1 Then Return False
    If a(0) <> b(0) Then Return False            ' evita "egan" ~ "megan"
    Return jaroWinkler(a, b) >= 92.0
End Function

Dim contiene As System.Func(Of System.Collections.Generic.List(Of String), String, Boolean) = Function(lista As System.Collections.Generic.List(Of String), w As String) As Boolean
    For Each x As String In lista
        If mismaPalabra(x, w) Then Return True
    Next
    Return False
End Function

' ---------- Validacion de columnas ----------
For Each col As String In New String() {in_ColNombreTracker, in_ColIndexTracker}
    If Not in_dtTracker.Columns.Contains(col) Then Throw New System.ArgumentException("El tracker no tiene la columna: " & col)
Next
For Each col As String In New String() {in_ColEntidad, in_ColPersona, in_ColIndexPractifi}
    If Not in_dtPractifi.Columns.Contains(col) Then Throw New System.ArgumentException("Practifi no tiene la columna: " & col)
Next

' ---------- 3. Candidatos de Practifi (Entity Name y Person: Full Name -> entidad) ----------
Dim candTokens As New System.Collections.Generic.List(Of System.Collections.Generic.List(Of String))
Dim candTexto As New System.Collections.Generic.List(Of String)
Dim candEntidad As New System.Collections.Generic.List(Of String)

Dim valorTexto As System.Func(Of Object, String) = Function(o As Object) As String
    If o Is Nothing OrElse System.Convert.IsDBNull(o) Then Return ""
    Return o.ToString().Trim()
End Function

For Each fila As System.Data.DataRow In in_dtPractifi.Rows
    Dim ent As String = valorTexto(fila(in_ColEntidad))
    If ent.Length = 0 Then Continue For
    For Each texto As String In New String() {ent, valorTexto(fila(in_ColPersona))}
        Dim tk As System.Collections.Generic.List(Of String) = tokensUtiles(texto)
        If tk.Count = 0 Then Continue For
        candTokens.Add(tk)
        candTexto.Add(String.Join(" ", tk))
        candEntidad.Add(ent)
    Next
Next

' ---------- 4. Busqueda: cada cliente del tracker contra todos los candidatos ----------
Dim asignadoA As New System.Collections.Generic.Dictionary(Of String, Integer)   ' entidad -> indice tracker
Dim puntajeAsig As New System.Collections.Generic.Dictionary(Of String, Double)  ' entidad -> puntaje

For t As Integer = 0 To in_dtTracker.Rows.Count - 1
    Dim nombreCompleto As String = valorTexto(in_dtTracker.Rows(t)(in_ColNombreTracker))
    If nombreCompleto.Length = 0 Then Continue For
    Dim posComa As Integer = nombreCompleto.IndexOf(","c)
    Dim apellidos As System.Collections.Generic.List(Of String)
    Dim nombres As System.Collections.Generic.List(Of String)
    If posComa >= 0 Then
        apellidos = tokensUtiles(nombreCompleto.Substring(0, posComa))
        nombres = tokensUtiles(nombreCompleto.Substring(posComa + 1))
    Else
        apellidos = tokensUtiles(nombreCompleto)
        nombres = New System.Collections.Generic.List(Of String)
    End If
    Dim todos As New System.Collections.Generic.List(Of String)(apellidos)
    todos.AddRange(nombres)
    If todos.Count = 0 Then Continue For
    Dim textoTracker As String = String.Join(" ", todos)
    Dim soloApellido As Boolean = (nombres.Count = 0)     ' ej. "Goodstein, TUW"

    Dim puntajes As New System.Collections.Generic.Dictionary(Of String, Double)
    For idx As Integer = 0 To candTokens.Count - 1
        Dim ct As System.Collections.Generic.List(Of String) = candTokens(idx)
        ' Guarda 1: al menos un apellido presente en el candidato
        Dim okApellido As Boolean = False
        For Each a As String In apellidos
            If contiene(ct, a) Then
                okApellido = True
                Exit For
            End If
        Next
        If Not okApellido Then Continue For
        ' Guarda 2: al menos un nombre de pila presente (que no sea a la vez un apellido)
        Dim okNombre As Boolean = soloApellido
        If Not okNombre Then
            For Each n As String In nombres
                For Each c As String In ct
                    If mismaPalabra(n, c) AndAlso Not contiene(apellidos, c) Then
                        okNombre = True
                        Exit For
                    End If
                Next
                If okNombre Then Exit For
            Next
        End If
        If Not okNombre Then Continue For

        Dim s As Double = 0.6 * tokenSet(textoTracker, candTexto(idx)) + 0.4 * ratio(ordenarTokens(textoTracker), ordenarTokens(candTexto(idx)))
        If soloApellido Then s = System.Math.Min(s, 89.0)  ' sin nombre de pila: nunca automatico
        Dim ent As String = candEntidad(idx)
        If Not puntajes.ContainsKey(ent) OrElse s > puntajes(ent) Then puntajes(ent) = s
    Next

    ' Mejor entidad del cliente, mas cualquier otra >= 90 (hogar dividido en dos entidades)
    Dim mejorEnt As String = ""
    Dim mejor As Double = 0.0
    For Each kv As System.Collections.Generic.KeyValuePair(Of String, Double) In puntajes
        If kv.Value > mejor Then
            mejor = kv.Value
            mejorEnt = kv.Key
        End If
    Next
    For Each kv As System.Collections.Generic.KeyValuePair(Of String, Double) In puntajes
        If kv.Value >= 75.0 AndAlso (kv.Value >= 90.0 OrElse kv.Key = mejorEnt) Then
            ' Si otra fila del tracker ya reclamo esta entidad, gana el mayor puntaje
            If Not asignadoA.ContainsKey(kv.Key) OrElse kv.Value > puntajeAsig(kv.Key) Then
                asignadoA(kv.Key) = t
                puntajeAsig(kv.Key) = kv.Value
            End If
        End If
    Next
Next

' ---------- 5. Tabla de salida unica ----------
out_dtResultado = New System.Data.DataTable("Resultado")
out_dtResultado.Columns.Add("Tracker_Index", in_dtTracker.Columns(in_ColIndexTracker).DataType)
out_dtResultado.Columns.Add("Tracker_FullName", GetType(String))
out_dtResultado.Columns.Add("Practifi_Index", in_dtPractifi.Columns(in_ColIndexPractifi).DataType)
out_dtResultado.Columns.Add("Practifi_Entidad", GetType(String))
out_dtResultado.Columns.Add("Practifi_Persona", GetType(String))
out_dtResultado.Columns.Add("Puntaje", GetType(Double))
out_dtResultado.Columns.Add("Clasificacion", GetType(String))

' Agrupar las filas de Practifi asignadas por cliente del tracker
Dim filasPorCliente As New System.Collections.Generic.Dictionary(Of Integer, System.Collections.Generic.List(Of Integer))
For pi As Integer = 0 To in_dtPractifi.Rows.Count - 1
    Dim ent As String = valorTexto(in_dtPractifi.Rows(pi)(in_ColEntidad))
    If ent.Length = 0 OrElse Not asignadoA.ContainsKey(ent) Then Continue For
    Dim ti As Integer = asignadoA(ent)
    If Not filasPorCliente.ContainsKey(ti) Then filasPorCliente(ti) = New System.Collections.Generic.List(Of Integer)
    filasPorCliente(ti).Add(pi)
Next

For t As Integer = 0 To in_dtTracker.Rows.Count - 1
    Dim filaT As System.Data.DataRow = in_dtTracker.Rows(t)
    Dim nombreT As String = valorTexto(filaT(in_ColNombreTracker))
    If filasPorCliente.ContainsKey(t) Then
        For Each pi As Integer In filasPorCliente(t)
            Dim filaP As System.Data.DataRow = in_dtPractifi.Rows(pi)
            Dim ent As String = valorTexto(filaP(in_ColEntidad))
            Dim pts As Double = System.Math.Round(puntajeAsig(ent), 2)
            out_dtResultado.Rows.Add(filaT(in_ColIndexTracker), nombreT, filaP(in_ColIndexPractifi), ent, valorTexto(filaP(in_ColPersona)), pts, If(pts >= 90.0, "COINCIDE", "REVISAR"))
        Next
    Else
        out_dtResultado.Rows.Add(filaT(in_ColIndexTracker), nombreT, System.DBNull.Value, "", "", 0.0, "SIN MATCH")
    End If
Next
