from flask import Flask, render_template, request, jsonify
import base64
import os
from lexer import lexer
from parser import parser, plot_ast
import io

main= Flask(__name__)

# Ensure the static folder exists for the AST image
if not os.path.exists('static'):
    os.makedirs('static')

def get_tokens(code):
    lexer.input(code)
    tokens_list = []
    while True:
        tok = lexer.token()
        if not tok: break
        tokens_list.append({
            "type": tok.type,
            "value": str(tok.value),
            "line": tok.lineno,
            "pos": tok.lexpos
        })
    return tokens_list

@main.route('/')
def index():
    return render_template('index.html')

@main.route('/analyze', methods=['POST'])
def analyze():
    data = request.json
    code = data.get('code', '')
    
    # 1. Get Tokens
    tokens = get_tokens(code)
    
    # 2. Parse and generate AST
    try:
        ast_result = parser.parse(code, lexer=lexer)
        # Save AST to static folder
        plot_ast(ast_result, filename="static/ast_output")
        ast_image_url = "/static/ast_output.png"
        success = True
        error_msg = ""
    except Exception as e:
        success = False
        ast_image_url = ""
        error_msg = str(e)

    return jsonify({
        "success": success,
        "tokens": tokens,
        "ast_image": ast_image_url,
        "ast_raw": str(ast_result) if success else None,
        "error": error_msg
    })

if __name__ == '__main__':
    main.run(debug=True, port=5000)