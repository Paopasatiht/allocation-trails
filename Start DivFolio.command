#!/bin/zsh
cd "${0:A:h}" || exit 1
echo 'Starting DivFolio at http://127.0.0.1:3838'
if [[ -x .local/run ]]; then
  runner=.local/run
elif command -v Rscript >/dev/null; then
  runner=Rscript
elif [[ -x /usr/local/bin/Rscript ]]; then
  runner=/usr/local/bin/Rscript
else
  echo 'กรุณาติดตั้ง R และแพ็กเกจตาม README.md ก่อนเปิด DivFolio'
  exit 1
fi
exec "$runner" -e 'suppressPackageStartupMessages(source("app.R")); shiny::runApp(shiny::shinyApp(ui, server), host="127.0.0.1", port=3838, launch.browser=Sys.getenv("DIVFOLIO_BROWSER","yes")=="yes")'
