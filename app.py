from flask import Flask, request, jsonify
from flask_cors import CORS
import subprocess
import os

app = Flask(__name__)
CORS(app)

BASE_PATH = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', 'cobol-engine'))

def run_cobol(exe_name, args=[]):
    try:
        exe_path = os.path.join(BASE_PATH, exe_name)
        result = subprocess.run([exe_path] + args, capture_output=True, text=True)
        return {
            "stdout": result.stdout,
            "stderr": result.stderr,
            "returncode": result.returncode
        }
    except Exception as e:
        return {"error": str(e)}

@app.route("/registrar", methods=["POST"])
def registrar():
    data = request.json
    return jsonify(run_cobol("registrar_cliente.exe"))

@app.route("/actualizar", methods=["POST"])
def actualizar():
    return jsonify(run_cobol("actualizar_cliente.exe"))

@app.route("/consultar", methods=["GET"])
def consultar():
    return jsonify(run_cobol("consultar_historial.exe"))

@app.route("/etiquetar", methods=["POST"])
def etiquetar():
    return jsonify(run_cobol("etiquetar_cliente.exe"))

@app.route("/reporte", methods=["GET"])
def reporte():
    return jsonify(run_cobol("generar_reporte.exe"))

@app.route("/importar", methods=["POST"])
def importar():
    return jsonify(run_cobol("importar_vcf.exe"))

@app.route("/exportar", methods=["GET"])
def exportar():
    return jsonify(run_cobol("exportar_vcf.exe"))

@app.route("/")
def home():
    return jsonify({"status": "API COBOL funcionando"})

if __name__ == "__main__":
    app.run(host="0.0.0.0", port=5000)
