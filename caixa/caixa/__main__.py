import os

import uvicorn

from .app import create_app

if __name__ == "__main__":
    port = int(os.environ.get("PORT", "8000"))
    print(f"Caixa rodando em http://127.0.0.1:{port}")
    # Só escuta no próprio computador: seus dados financeiros não ficam expostos na rede.
    uvicorn.run(create_app(), host="127.0.0.1", port=port)
