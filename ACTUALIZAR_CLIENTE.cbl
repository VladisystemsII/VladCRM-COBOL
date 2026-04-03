*> VladCRM-COBOL v1.0
*> Modulo  : ACTUALIZAR-CLIENTE v1.0
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Funcion : Busca contacto por telefono en CSV y actualiza sus datos

IDENTIFICATION DIVISION.
PROGRAM-ID. ACTUALIZAR-CLIENTE.
AUTHOR. VLADISYSTEMS.

ENVIRONMENT DIVISION.
CONFIGURATION SECTION.
SOURCE-COMPUTER. WINDOWS.
OBJECT-COMPUTER. WINDOWS.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT ARCHIVO-ENTRADA
        ASSIGN TO "clientes_nuevos.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-ENT.
    SELECT ARCHIVO-TEMPORAL
        ASSIGN TO "clientes_temp.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-TMP.

DATA DIVISION.

FILE SECTION.
FD ARCHIVO-ENTRADA.
01 FS-LINEA-ENT PIC X(500).

FD ARCHIVO-TEMPORAL.
01 FS-LINEA-TMP PIC X(500).

WORKING-STORAGE SECTION.

*> Datos del cliente a buscar
01 WS-BUSQUEDA.
    05 WS-TEL-BUSCAR     PIC X(20).

*> Datos nuevos para actualizar
01 WS-NUEVO.
    05 WS-NUEVO-NOMBRE   PIC X(100).
    05 WS-NUEVO-CORREO   PIC X(100).
    05 WS-NUEVO-CAT      PIC X(30).

*> Campos del registro actual leido del CSV
01 WS-CAMPOS.
    05 WS-CAMPO-NOMBRE   PIC X(100).
    05 WS-CAMPO-TEL      PIC X(20).
    05 WS-CAMPO-CORREO   PIC X(100).
    05 WS-CAMPO-CAT      PIC X(30).
    05 WS-CAMPO-FECHA    PIC X(10).
    05 WS-CAMPO-ESTADO   PIC X(10).
    05 WS-CAMPO-FUENTE   PIC X(10).

*> Control general
01 WS-CONTROL.
    05 WS-RESULTADO      PIC X(10).
        88 RESULTADO-OK  VALUE "OK".
    05 WS-MENSAJE        PIC X(80).
    05 WS-STATUS-ENT     PIC XX.
    05 WS-STATUS-TMP     PIC XX.
    05 WS-ENCONTRADO     PIC 9(1) VALUE 0.
        88 CLIENTE-ENCONTRADO VALUE 1.
    05 WS-EOF            PIC 9(1) VALUE 0.
        88 FIN-ARCHIVO   VALUE 1.
    05 WS-OPCION         PIC X(1).

*> Variables de parseo CSV
01 WS-PARSEO.
    05 WS-LINEA-WORK     PIC X(500).
    05 WS-LINEA-NUEVA    PIC X(500).
    05 WS-POS-INI        PIC 9(3) VALUE 1.
    05 WS-POS-ACT        PIC 9(3) VALUE 1.
    05 WS-CAMPO-NUM      PIC 9(1) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-BUFFER         PIC X(200).
    05 WS-BUF-LEN        PIC 9(3) VALUE 0.
    05 WS-LIN-LEN        PIC 9(3) VALUE 0.

*> Validacion correo
01 WS-CORREO-VAL.
    05 WS-ARROBA-POS     PIC 9(3) VALUE 0.
    05 WS-PUNTO-POS      PIC 9(3) VALUE 0.
    05 WS-CORREO-LEN     PIC 9(3) VALUE 0.
    05 WS-IDX            PIC 9(3) VALUE 0.
    05 WS-CHR            PIC X(1).

*> Categorias validas
01 WS-CAT-VALIDA         PIC 9(1) VALUE 0.
    88 CATEGORIA-VALIDA  VALUE 1.

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-CAPTURAR-BUSQUEDA
    PERFORM 3000-VERIFICAR-ARCHIVO
    IF RESULTADO-OK
        PERFORM 4000-CAPTURAR-DATOS-NUEVOS
        PERFORM 5000-VALIDAR-DATOS-NUEVOS
    END-IF
    IF RESULTADO-OK
        PERFORM 6000-ACTUALIZAR-REGISTRO
    END-IF
    PERFORM 9000-FINALIZAR
    STOP RUN.

*> -------------------------------------------------------
*> 1000 INICIALIZAR
*> -------------------------------------------------------
1000-INICIALIZAR.
    MOVE SPACES TO WS-BUSQUEDA
    MOVE SPACES TO WS-NUEVO
    MOVE SPACES TO WS-MENSAJE
    MOVE "OK"   TO WS-RESULTADO
    MOVE 0      TO WS-ENCONTRADO
    MOVE 0      TO WS-EOF
    MOVE 0      TO WS-CAT-VALIDA
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " ACTUALIZAR-CLIENTE"
    DISPLAY "=================================="
    DISPLAY " ".

*> -------------------------------------------------------
*> 2000 CAPTURAR-BUSQUEDA
*> Solicita el telefono del contacto a actualizar
*> -------------------------------------------------------
2000-CAPTURAR-BUSQUEDA.
    DISPLAY "Telefono del cliente a actualizar: "
    ACCEPT WS-TEL-BUSCAR
    IF WS-TEL-BUSCAR = SPACES
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Telefono es obligatorio." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

*> -------------------------------------------------------
*> 3000 VERIFICAR-ARCHIVO
*> Confirma que el archivo CSV existe
*> -------------------------------------------------------
3000-VERIFICAR-ARCHIVO.
    IF RESULTADO-OK
        OPEN INPUT ARCHIVO-ENTRADA
        IF WS-STATUS-ENT NOT = "00"
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: No existe clientes_nuevos.csv."
                TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        ELSE
            CLOSE ARCHIVO-ENTRADA
        END-IF
    END-IF.

*> -------------------------------------------------------
*> 4000 CAPTURAR-DATOS-NUEVOS
*> Solicita los nuevos valores al usuario
*> -------------------------------------------------------
4000-CAPTURAR-DATOS-NUEVOS.
    DISPLAY " "
    DISPLAY "--- Ingrese nuevos datos ---"
    DISPLAY "(Enter para mantener valor actual)"
    DISPLAY " "
    DISPLAY "Nuevo nombre: "
    ACCEPT WS-NUEVO-NOMBRE
    DISPLAY "Nuevo correo: "
    ACCEPT WS-NUEVO-CORREO
    DISPLAY "Nueva categoria"
    DISPLAY "(cliente/prospecto/proveedor/inactivo/prioritario): "
    ACCEPT WS-NUEVO-CAT.

*> -------------------------------------------------------
*> 5000 VALIDAR-DATOS-NUEVOS
*> Solo valida campos que el usuario cambio
*> -------------------------------------------------------
5000-VALIDAR-DATOS-NUEVOS.
    IF WS-NUEVO-CORREO NOT = SPACES
        PERFORM 5100-VALIDAR-CORREO
    END-IF
    IF RESULTADO-OK AND WS-NUEVO-CAT NOT = SPACES
        PERFORM 5200-VALIDAR-CATEGORIA
    END-IF.

5100-VALIDAR-CORREO.
    MOVE 0 TO WS-ARROBA-POS
    MOVE 0 TO WS-PUNTO-POS
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-NUEVO-CORREO))
        TO WS-CORREO-LEN
    PERFORM VARYING WS-IDX FROM 1 BY 1
        UNTIL WS-IDX > WS-CORREO-LEN
        MOVE WS-NUEVO-CORREO(WS-IDX:1) TO WS-CHR
        IF WS-CHR = "@"
            MOVE WS-IDX TO WS-ARROBA-POS
        END-IF
        IF WS-CHR = "." AND WS-ARROBA-POS > 0
            MOVE WS-IDX TO WS-PUNTO-POS
        END-IF
    END-PERFORM
    IF WS-ARROBA-POS = 0 OR WS-PUNTO-POS = 0
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Correo invalido (falta @ o punto)."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF
    IF RESULTADO-OK AND WS-PUNTO-POS <= WS-ARROBA-POS
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Correo invalido (punto antes del @)."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

5200-VALIDAR-CATEGORIA.
    MOVE 0 TO WS-CAT-VALIDA
    IF FUNCTION TRIM(WS-NUEVO-CAT) = "cliente"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-NUEVO-CAT) = "prospecto"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-NUEVO-CAT) = "proveedor"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-NUEVO-CAT) = "inactivo"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-NUEVO-CAT) = "prioritario"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF NOT CATEGORIA-VALIDA
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Categoria invalida." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

*> -------------------------------------------------------
*> 6000 ACTUALIZAR-REGISTRO
*> Lee CSV, busca por telefono, reescribe con datos nuevos
*> -------------------------------------------------------
6000-ACTUALIZAR-REGISTRO.
    MOVE 0 TO WS-EOF
    MOVE 0 TO WS-ENCONTRADO
    OPEN INPUT ARCHIVO-ENTRADA
    OPEN OUTPUT ARCHIVO-TEMPORAL
    PERFORM UNTIL FIN-ARCHIVO
        READ ARCHIVO-ENTRADA INTO FS-LINEA-ENT
            AT END MOVE 1 TO WS-EOF
            NOT AT END
                PERFORM 6100-PARSEAR-LINEA
                PERFORM 6200-PROCESAR-REGISTRO
        END-READ
    END-PERFORM
    CLOSE ARCHIVO-ENTRADA
    CLOSE ARCHIVO-TEMPORAL
    IF CLIENTE-ENCONTRADO
        PERFORM 6300-REEMPLAZAR-ARCHIVO
    ELSE
        MOVE "ERROR" TO WS-RESULTADO
        STRING "ERROR: Telefono "
            DELIMITED SIZE
            FUNCTION TRIM(WS-TEL-BUSCAR)
            DELIMITED SIZE
            " no encontrado."
            DELIMITED SIZE
            INTO WS-MENSAJE
        END-STRING
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

*> Parsea una linea CSV en campos individuales
6100-PARSEAR-LINEA.
    MOVE SPACES     TO WS-CAMPOS
    MOVE FS-LINEA-ENT TO WS-LINEA-WORK
    MOVE 1          TO WS-POS-INI
    MOVE 1          TO WS-POS-ACT
    MOVE 0          TO WS-CAMPO-NUM
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-LINEA-WORK))
        TO WS-LIN-LEN
    PERFORM UNTIL WS-POS-ACT > WS-LIN-LEN + 1
        MOVE WS-LINEA-WORK(WS-POS-ACT:1) TO WS-CHAR
        IF WS-CHAR = "," OR WS-POS-ACT > WS-LIN-LEN
            ADD 1 TO WS-CAMPO-NUM
            MOVE WS-LINEA-WORK(WS-POS-INI:
                WS-POS-ACT - WS-POS-INI) TO WS-BUFFER
            EVALUATE WS-CAMPO-NUM
                WHEN 1 MOVE WS-BUFFER TO WS-CAMPO-NOMBRE
                WHEN 2 MOVE WS-BUFFER TO WS-CAMPO-TEL
                WHEN 3 MOVE WS-BUFFER TO WS-CAMPO-CORREO
                WHEN 4 MOVE WS-BUFFER TO WS-CAMPO-CAT
                WHEN 5 MOVE WS-BUFFER TO WS-CAMPO-FECHA
                WHEN 6 MOVE WS-BUFFER TO WS-CAMPO-ESTADO
                WHEN 7 MOVE WS-BUFFER TO WS-CAMPO-FUENTE
            END-EVALUATE
            ADD 1 TO WS-POS-ACT
            MOVE WS-POS-ACT TO WS-POS-INI
        ELSE
            ADD 1 TO WS-POS-ACT
        END-IF
    END-PERFORM.

*> Decide si actualizar o copiar el registro sin cambios
6200-PROCESAR-REGISTRO.
    IF FUNCTION TRIM(WS-CAMPO-TEL) =
       FUNCTION TRIM(WS-TEL-BUSCAR)
        MOVE 1 TO WS-ENCONTRADO
        IF WS-NUEVO-NOMBRE NOT = SPACES
            MOVE FUNCTION TRIM(WS-NUEVO-NOMBRE)
                TO WS-CAMPO-NOMBRE
        END-IF
        IF WS-NUEVO-CORREO NOT = SPACES
            MOVE FUNCTION TRIM(WS-NUEVO-CORREO)
                TO WS-CAMPO-CORREO
        END-IF
        IF WS-NUEVO-CAT NOT = SPACES
            MOVE FUNCTION TRIM(WS-NUEVO-CAT)
                TO WS-CAMPO-CAT
        END-IF
    END-IF
    STRING
        FUNCTION TRIM(WS-CAMPO-NOMBRE)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-TEL)     DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-CORREO)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-CAT)     DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-FECHA)   DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-ESTADO)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-FUENTE)  DELIMITED SIZE
        INTO WS-LINEA-NUEVA
    END-STRING
    MOVE WS-LINEA-NUEVA TO FS-LINEA-TMP
    WRITE FS-LINEA-TMP.

*> Reemplaza el CSV original con el temporal actualizado
6300-REEMPLAZAR-ARCHIVO.
    MOVE 0 TO WS-EOF
    OPEN INPUT ARCHIVO-TEMPORAL
    OPEN OUTPUT ARCHIVO-ENTRADA
    PERFORM UNTIL FIN-ARCHIVO
        READ ARCHIVO-TEMPORAL INTO FS-LINEA-TMP
            AT END MOVE 1 TO WS-EOF
            NOT AT END
                MOVE FS-LINEA-TMP TO FS-LINEA-ENT
                WRITE FS-LINEA-ENT
        END-READ
    END-PERFORM
    CLOSE ARCHIVO-TEMPORAL
    CLOSE ARCHIVO-ENTRADA
    DISPLAY " "
    DISPLAY "=================================="
    DISPLAY " CLIENTE ACTUALIZADO OK"
    DISPLAY "=================================="
    DISPLAY " Telefono : " FUNCTION TRIM(WS-TEL-BUSCAR)
    IF WS-NUEVO-NOMBRE NOT = SPACES
        DISPLAY " Nombre   : " FUNCTION TRIM(WS-NUEVO-NOMBRE)
    END-IF
    IF WS-NUEVO-CORREO NOT = SPACES
        DISPLAY " Correo   : " FUNCTION TRIM(WS-NUEVO-CORREO)
    END-IF
    IF WS-NUEVO-CAT NOT = SPACES
        DISPLAY " Categoria: " FUNCTION TRIM(WS-NUEVO-CAT)
    END-IF
    DISPLAY "==================================".

*> -------------------------------------------------------
*> 8000 MOSTRAR-ERROR
*> -------------------------------------------------------
8000-MOSTRAR-ERROR.
    DISPLAY " "
    DISPLAY "*** " WS-MENSAJE
    DISPLAY " ".

*> -------------------------------------------------------
*> 9000 FINALIZAR
*> -------------------------------------------------------
9000-FINALIZAR.
    DISPLAY " "
    DISPLAY "Resultado: " WS-RESULTADO
    DISPLAY "--- Fin ACTUALIZAR-CLIENTE ---"
    DISPLAY " ".
    