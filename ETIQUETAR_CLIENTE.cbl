*> VladCRM-COBOL v1.0
*> Modulo  : ETIQUETAR-CLIENTE v1.0
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Funcion : Cambia la categoria de un cliente en el CSV
*> Categorias validas:
*>   cliente, prospecto, proveedor, inactivo, prioritario

IDENTIFICATION DIVISION.
PROGRAM-ID. ETIQUETAR-CLIENTE.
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

*> Busqueda y nueva etiqueta
01 WS-TEL-BUSCAR         PIC X(20).
01 WS-NUEVA-CATEGORIA    PIC X(30).
01 WS-CAT-ANTERIOR       PIC X(30).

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
    05 WS-CAT-VALIDA     PIC 9(1) VALUE 0.
        88 CATEGORIA-VALIDA VALUE 1.

*> Campos del registro leido del CSV
01 WS-CAMPOS.
    05 WS-CAMPO-NOMBRE   PIC X(100).
    05 WS-CAMPO-TEL      PIC X(20).
    05 WS-CAMPO-CORREO   PIC X(100).
    05 WS-CAMPO-CAT      PIC X(30).
    05 WS-CAMPO-FECHA    PIC X(10).
    05 WS-CAMPO-ESTADO   PIC X(10).
    05 WS-CAMPO-FUENTE   PIC X(10).

*> Variables de parseo CSV
01 WS-PARSEO.
    05 WS-LINEA-WORK     PIC X(500).
    05 WS-LINEA-NUEVA    PIC X(500).
    05 WS-POS-INI        PIC 9(3) VALUE 1.
    05 WS-POS-ACT        PIC 9(3) VALUE 1.
    05 WS-CAMPO-NUM      PIC 9(1) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-BUFFER         PIC X(200).
    05 WS-LIN-LEN        PIC 9(3) VALUE 0.

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-CAPTURAR-DATOS
    PERFORM 3000-VALIDAR-CATEGORIA
    IF RESULTADO-OK
        PERFORM 4000-VERIFICAR-ARCHIVO
    END-IF
    IF RESULTADO-OK
        PERFORM 5000-ACTUALIZAR-ETIQUETA
    END-IF
    PERFORM 9000-FINALIZAR
    STOP RUN.

*> -------------------------------------------------------
*> 1000 INICIALIZAR
*> -------------------------------------------------------
1000-INICIALIZAR.
    MOVE SPACES  TO WS-TEL-BUSCAR
    MOVE SPACES  TO WS-NUEVA-CATEGORIA
    MOVE SPACES  TO WS-CAT-ANTERIOR
    MOVE SPACES  TO WS-MENSAJE
    MOVE "OK"    TO WS-RESULTADO
    MOVE 0       TO WS-ENCONTRADO
    MOVE 0       TO WS-EOF
    MOVE 0       TO WS-CAT-VALIDA
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " ETIQUETAR-CLIENTE"
    DISPLAY "=================================="
    DISPLAY " ".

*> -------------------------------------------------------
*> 2000 CAPTURAR-DATOS
*> -------------------------------------------------------
2000-CAPTURAR-DATOS.
    DISPLAY "Telefono del cliente a etiquetar: "
    ACCEPT WS-TEL-BUSCAR
    IF WS-TEL-BUSCAR = SPACES
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Telefono es obligatorio." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF
    IF RESULTADO-OK
        DISPLAY " "
        DISPLAY "Categorias disponibles:"
        DISPLAY "  1. cliente"
        DISPLAY "  2. prospecto"
        DISPLAY "  3. proveedor"
        DISPLAY "  4. inactivo"
        DISPLAY "  5. prioritario"
        DISPLAY " "
        DISPLAY "Nueva categoria: "
        ACCEPT WS-NUEVA-CATEGORIA
        IF WS-NUEVA-CATEGORIA = SPACES
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: Categoria es obligatoria." TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        END-IF
    END-IF.

*> -------------------------------------------------------
*> 3000 VALIDAR-CATEGORIA
*> Solo acepta valores del catalogo oficial
*> -------------------------------------------------------
3000-VALIDAR-CATEGORIA.
    IF RESULTADO-OK
        MOVE 0 TO WS-CAT-VALIDA
        IF FUNCTION TRIM(WS-NUEVA-CATEGORIA) = "cliente"
            MOVE 1 TO WS-CAT-VALIDA
        END-IF
        IF FUNCTION TRIM(WS-NUEVA-CATEGORIA) = "prospecto"
            MOVE 1 TO WS-CAT-VALIDA
        END-IF
        IF FUNCTION TRIM(WS-NUEVA-CATEGORIA) = "proveedor"
            MOVE 1 TO WS-CAT-VALIDA
        END-IF
        IF FUNCTION TRIM(WS-NUEVA-CATEGORIA) = "inactivo"
            MOVE 1 TO WS-CAT-VALIDA
        END-IF
        IF FUNCTION TRIM(WS-NUEVA-CATEGORIA) = "prioritario"
            MOVE 1 TO WS-CAT-VALIDA
        END-IF
        IF NOT CATEGORIA-VALIDA
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: Categoria invalida." TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        END-IF
    END-IF.

*> -------------------------------------------------------
*> 4000 VERIFICAR-ARCHIVO
*> -------------------------------------------------------
4000-VERIFICAR-ARCHIVO.
    OPEN INPUT ARCHIVO-ENTRADA
    IF WS-STATUS-ENT NOT = "00"
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: No existe clientes_nuevos.csv."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    ELSE
        CLOSE ARCHIVO-ENTRADA
    END-IF.

*> -------------------------------------------------------
*> 5000 ACTUALIZAR-ETIQUETA
*> Lee CSV, cambia categoria del cliente encontrado
*> -------------------------------------------------------
5000-ACTUALIZAR-ETIQUETA.
    MOVE 0 TO WS-EOF
    MOVE 0 TO WS-ENCONTRADO
    OPEN INPUT ARCHIVO-ENTRADA
    OPEN OUTPUT ARCHIVO-TEMPORAL
    PERFORM UNTIL FIN-ARCHIVO
        READ ARCHIVO-ENTRADA INTO FS-LINEA-ENT
            AT END MOVE 1 TO WS-EOF
            NOT AT END
                PERFORM 5100-PARSEAR-LINEA
                PERFORM 5200-PROCESAR-REGISTRO
        END-READ
    END-PERFORM
    CLOSE ARCHIVO-ENTRADA
    CLOSE ARCHIVO-TEMPORAL
    IF CLIENTE-ENCONTRADO
        PERFORM 5300-REEMPLAZAR-ARCHIVO
    ELSE
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Telefono no encontrado." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

5100-PARSEAR-LINEA.
    MOVE SPACES       TO WS-CAMPOS
    MOVE FS-LINEA-ENT TO WS-LINEA-WORK
    MOVE 1            TO WS-POS-INI
    MOVE 1            TO WS-POS-ACT
    MOVE 0            TO WS-CAMPO-NUM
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

5200-PROCESAR-REGISTRO.
    IF FUNCTION TRIM(WS-CAMPO-TEL) =
       FUNCTION TRIM(WS-TEL-BUSCAR)
        MOVE 1 TO WS-ENCONTRADO
        MOVE WS-CAMPO-CAT TO WS-CAT-ANTERIOR
        MOVE FUNCTION TRIM(WS-NUEVA-CATEGORIA)
            TO WS-CAMPO-CAT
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

5300-REEMPLAZAR-ARCHIVO.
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
    DISPLAY " ETIQUETA ACTUALIZADA OK"
    DISPLAY "=================================="
    DISPLAY " Telefono  : " FUNCTION TRIM(WS-TEL-BUSCAR)
    DISPLAY " Nombre    : " FUNCTION TRIM(WS-CAMPO-NOMBRE)
    DISPLAY " Categoria : "
        FUNCTION TRIM(WS-CAT-ANTERIOR)
        " --> "
        FUNCTION TRIM(WS-NUEVA-CATEGORIA)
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
    DISPLAY "--- Fin ETIQUETAR-CLIENTE ---"
    DISPLAY " ".
    