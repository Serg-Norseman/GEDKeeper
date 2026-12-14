; "GEDKeeper", the personal genealogical database editor.
; Copyright (C) 2009-2025 by Sergey V. Zhdanovskih.
; This file is part of "GEDKeeper".

Unicode true

!include "MUI2.nsh"
!define MUI_ICON "..\projects\GEDKeeper_48.ico"

; Keep the installer language choice between runs
!define MUI_LANGDLL_REGISTRY_ROOT "HKCU"
!define MUI_LANGDLL_REGISTRY_KEY "Software\GEDKeeper3"
!define MUI_LANGDLL_REGISTRY_VALUENAME "InstallerLang"

Name "GEDKeeper"
; APP_VER is passed by the packaging scripts: makensis /DAPP_VER=x.y.z
!ifndef APP_VER
!define APP_VER "0.0.0"
!endif
OutFile "gedkeeper_${APP_VER}_win64.exe"
InstallDir $PROGRAMFILES64\GEDKeeper3

CRCCheck on
SetCompress auto
;SetCompressor lzma
SetDatablockOptimize on
AllowRootDirInstall false
XPStyle on

ShowInstDetails show
RequestExecutionLevel admin


!insertmacro MUI_LANGUAGE "English"
LangString gkreq ${LANG_ENGLISH} "GEDKeeper3 (required)"
LangString gkscr ${LANG_ENGLISH} "Script samples"
LangString gkreg ${LANG_ENGLISH} "System registration"
LangString gklang ${LANG_ENGLISH} "Languages"
LangString gkplg ${LANG_ENGLISH} "Plugins"
LangString gkp_calc ${LANG_ENGLISH} "Expression calculator"
LangString gkp_calendar ${LANG_ENGLISH} "Calendar"
LangString gkp_nb ${LANG_ENGLISH} "Names book"
LangString gkp_timeline ${LANG_ENGLISH} "Time line"
LangString gkp_ts ${LANG_ENGLISH} "Text search"
LangString gkp_cl ${LANG_ENGLISH} "Conway Life"
LangString gkp_cloud ${LANG_ENGLISH} "Words Cloud"
LangString gkp_stdreports ${LANG_ENGLISH} "Standard Reports"
LangString gkp_docscanner ${LANG_ENGLISH} "Document scanner"
LangString gkp_genetix ${LANG_ENGLISH} "Genetix"
LangString gkp_vision ${LANG_ENGLISH} "Computer vision"
LangString gkp_navig ${LANG_ENGLISH} "Navigator"
LangString gk_shellopen ${LANG_ENGLISH} "Open"

!insertmacro MUI_LANGUAGE "Russian"
LangString gkreq ${LANG_RUSSIAN} "GEDKeeper3 (необходимо)"
LangString gkscr ${LANG_RUSSIAN} "Примеры скриптов"
LangString gkreg ${LANG_RUSSIAN} "Регистрация в системе"
LangString gklang ${LANG_RUSSIAN} "Языки"
LangString gkplg ${LANG_RUSSIAN} "Плагины"
LangString gkp_calc ${LANG_RUSSIAN} "Калькулятор выражений"
LangString gkp_calendar ${LANG_RUSSIAN} "Календарь"
LangString gkp_nb ${LANG_RUSSIAN} "Справочник имен"
LangString gkp_timeline ${LANG_RUSSIAN} "Линия времени"
LangString gkp_ts ${LANG_RUSSIAN} "Полнотекстовый поиск"
LangString gkp_cl ${LANG_RUSSIAN} "Игра 'Жизнь Конвея'"
LangString gkp_cloud ${LANG_RUSSIAN} "Облако слов/тэгов"
LangString gkp_stdreports ${LANG_RUSSIAN} "Стандартные отчеты"
LangString gkp_docscanner ${LANG_RUSSIAN} "Сканер документов"
LangString gkp_genetix ${LANG_RUSSIAN} "Genetix"
LangString gkp_vision ${LANG_RUSSIAN} "Компьютерное зрение"
LangString gkp_navig ${LANG_RUSSIAN} "Навигатор"
LangString gk_shellopen ${LANG_RUSSIAN} "Открыть"

!insertmacro MUI_LANGUAGE "Ukrainian"
LangString gkreq ${LANG_UKRAINIAN} "GEDKeeper3 (потрібний)"
LangString gkscr ${LANG_UKRAINIAN} "Приклади скриптів"
LangString gkreg ${LANG_UKRAINIAN} "Реєстрація в системі"
LangString gklang ${LANG_UKRAINIAN} "Мови"
LangString gkplg ${LANG_UKRAINIAN} "Плагіни"
LangString gkp_calc ${LANG_UKRAINIAN} "Калькулятор виразів"
LangString gkp_calendar ${LANG_UKRAINIAN} "Календар"
LangString gkp_nb ${LANG_UKRAINIAN} "Довідник імен"
LangString gkp_timeline ${LANG_UKRAINIAN} "Лінія часу"
LangString gkp_ts ${LANG_UKRAINIAN} "Повнотекстовий пошук"
LangString gkp_cl ${LANG_UKRAINIAN} "Гра 'Життя Конвея'"
LangString gkp_cloud ${LANG_UKRAINIAN} "Хмара слів"
LangString gkp_stdreports ${LANG_UKRAINIAN} "Стандартні звіти"
LangString gkp_docscanner ${LANG_UKRAINIAN} "Сканер документів"
LangString gkp_genetix ${LANG_UKRAINIAN} "Genetix"
LangString gkp_vision ${LANG_UKRAINIAN} "Комп'ютерний зір"
LangString gkp_navig ${LANG_UKRAINIAN} "Навігатор"
LangString gk_shellopen ${LANG_UKRAINIAN} "Відкрити"

!insertmacro MUI_LANGUAGE "Polish"
LangString gkreq ${LANG_POLISH} "GEDKeeper3 (wymagany)"
LangString gkscr ${LANG_POLISH} "Przykłady skryptów"
LangString gkreg ${LANG_POLISH} "Rejestracja w systemie"
LangString gklang ${LANG_POLISH} "Języki"
LangString gkplg ${LANG_POLISH} "Wtyczki"
LangString gkp_calc ${LANG_POLISH} "Kalkulator wyrażeń"
LangString gkp_calendar ${LANG_POLISH} "Kalendarz"
LangString gkp_nb ${LANG_POLISH} "Księga nazwisk"
LangString gkp_timeline ${LANG_POLISH} "Linia czasu"
LangString gkp_ts ${LANG_POLISH} "Wyszukiwanie tekstu"
LangString gkp_cl ${LANG_POLISH} "Gra w życie"
LangString gkp_cloud ${LANG_POLISH} "Chmura słów"
LangString gkp_stdreports ${LANG_POLISH} "Raporty standardowe"
LangString gkp_docscanner ${LANG_POLISH} "Skaner dokumentów"
LangString gkp_genetix ${LANG_POLISH} "Genetix"
LangString gkp_vision ${LANG_POLISH} "Widzenie komputerowe"
LangString gkp_navig ${LANG_POLISH} "Nawigator"
LangString gk_shellopen ${LANG_POLISH} "Otwórz"

!insertmacro MUI_LANGUAGE "French"
LangString gkreq ${LANG_FRENCH} "GEDKeeper3 (obligatoire)"
LangString gkscr ${LANG_FRENCH} "Exemples de scripts"
LangString gkreg ${LANG_FRENCH} "Enregistrement dans le système"
LangString gklang ${LANG_FRENCH} "Langues"
LangString gkplg ${LANG_FRENCH} "Plugins"
LangString gkp_calc ${LANG_FRENCH} "Calculateur d'expressions"
LangString gkp_calendar ${LANG_FRENCH} "Calendrier"
LangString gkp_nb ${LANG_FRENCH} "Répertoire des noms"
LangString gkp_timeline ${LANG_FRENCH} "Chronologie"
LangString gkp_ts ${LANG_FRENCH} "Recherche de texte"
LangString gkp_cl ${LANG_FRENCH} "Jeu de la vie"
LangString gkp_cloud ${LANG_FRENCH} "Nuage de mots"
LangString gkp_stdreports ${LANG_FRENCH} "Rapports standards"
LangString gkp_docscanner ${LANG_FRENCH} "Scanner de documents"
LangString gkp_genetix ${LANG_FRENCH} "Genetix"
LangString gkp_vision ${LANG_FRENCH} "Vision par ordinateur"
LangString gkp_navig ${LANG_FRENCH} "Navigateur"
LangString gk_shellopen ${LANG_FRENCH} "Ouvrir"

!insertmacro MUI_LANGUAGE "Italian"
LangString gkreq ${LANG_ITALIAN} "GEDKeeper3 (necessario)"
LangString gkscr ${LANG_ITALIAN} "Esempi di script"
LangString gkreg ${LANG_ITALIAN} "Registrazione del sistema"
LangString gklang ${LANG_ITALIAN} "Lingue"
LangString gkplg ${LANG_ITALIAN} "Plugins"
LangString gkp_calc ${LANG_ITALIAN} "Calcolatrice di espressioni"
LangString gkp_calendar ${LANG_ITALIAN} "Calendario"
LangString gkp_nb ${LANG_ITALIAN} "Libro dei nomi"
LangString gkp_timeline ${LANG_ITALIAN} "Sequenza temporale"
LangString gkp_ts ${LANG_ITALIAN} "Ricerca testo"
LangString gkp_cl ${LANG_ITALIAN} "Gioco della vita di Conway"
LangString gkp_cloud ${LANG_ITALIAN} "Nuvola di parole"
LangString gkp_stdreports ${LANG_ITALIAN} "Rapporti standard"
LangString gkp_docscanner ${LANG_ITALIAN} "Scanner di documenti"
LangString gkp_genetix ${LANG_ITALIAN} "Genetix"
LangString gkp_vision ${LANG_ITALIAN} "Visione artificiale"
LangString gkp_navig ${LANG_ITALIAN} "Navigatore"
LangString gk_shellopen ${LANG_ITALIAN} "Apri"

!insertmacro MUI_LANGUAGE "German"
LangString gkreq ${LANG_GERMAN} "GEDKeeper3 (benötigt)"
LangString gkscr ${LANG_GERMAN} "Skript-Beispiele"
LangString gkreg ${LANG_GERMAN} "Systemregistrierung"
LangString gklang ${LANG_GERMAN} "Sprachen"
LangString gkplg ${LANG_GERMAN} "Plugins"
LangString gkp_calc ${LANG_GERMAN} "Rechner"
LangString gkp_calendar ${LANG_GERMAN} "Kalender"
LangString gkp_nb ${LANG_GERMAN} "Namensbuch"
LangString gkp_timeline ${LANG_GERMAN} "Zeitleiste"
LangString gkp_ts ${LANG_GERMAN} "Textsuche"
LangString gkp_cl ${LANG_GERMAN} "Conways Spiel des Lebens"
LangString gkp_cloud ${LANG_GERMAN} "Wortwolke"
LangString gkp_stdreports ${LANG_GERMAN} "Standardberichte"
LangString gkp_docscanner ${LANG_GERMAN} "Dokumentenscanner"
LangString gkp_genetix ${LANG_GERMAN} "Genetix"
LangString gkp_vision ${LANG_GERMAN} "Computer Vision"
LangString gkp_navig ${LANG_GERMAN} "Navigator"
LangString gk_shellopen ${LANG_GERMAN} "Öffnen"

!insertmacro MUI_LANGUAGE "SimpChinese"
LangString gkreq ${LANG_SIMPCHINESE} "GEDKeeper3 (必需)"
LangString gkscr ${LANG_SIMPCHINESE} "脚本样例"
LangString gkreg ${LANG_SIMPCHINESE} "系统注册"
LangString gklang ${LANG_SIMPCHINESE} "语言"
LangString gkplg ${LANG_SIMPCHINESE} "插件"
LangString gkp_calc ${LANG_SIMPCHINESE} "表达式计算器"
LangString gkp_calendar ${LANG_SIMPCHINESE} "日历"
LangString gkp_nb ${LANG_SIMPCHINESE} "花名册"
LangString gkp_timeline ${LANG_SIMPCHINESE} "时间轴"
LangString gkp_ts ${LANG_SIMPCHINESE} "文本检索"
LangString gkp_cl ${LANG_SIMPCHINESE} "康威生命游戏"
LangString gkp_cloud ${LANG_SIMPCHINESE} "词云"
LangString gkp_stdreports ${LANG_SIMPCHINESE} "标准报告"
LangString gkp_docscanner ${LANG_SIMPCHINESE} "文档扫描仪"
LangString gkp_genetix ${LANG_SIMPCHINESE} "Genetix"
LangString gkp_vision ${LANG_SIMPCHINESE} "计算机视觉"
LangString gkp_navig ${LANG_SIMPCHINESE} "导航器"
LangString gk_shellopen ${LANG_SIMPCHINESE} "打开"

!insertmacro MUI_LANGUAGE "Czech"
LangString gkreq ${LANG_CZECH} "GEDKeeper3 (požadováno)"
LangString gkscr ${LANG_CZECH} "Příklady skriptů"
LangString gkreg ${LANG_CZECH} "Registrace v systému"
LangString gklang ${LANG_CZECH} "Jazyky"
LangString gkplg ${LANG_CZECH} "Pluginy"
LangString gkp_calc ${LANG_CZECH} "Kalkulátor výrazů"
LangString gkp_calendar ${LANG_CZECH} "Kalendář"
LangString gkp_nb ${LANG_CZECH} "Kniha jmen"
LangString gkp_timeline ${LANG_CZECH} "Časová osa"
LangString gkp_ts ${LANG_CZECH} "Hledání textu"
LangString gkp_cl ${LANG_CZECH} "Conwayova hra života"
LangString gkp_cloud ${LANG_CZECH} "Slovní mrak"
LangString gkp_stdreports ${LANG_CZECH} "Standardní přehledy"
LangString gkp_docscanner ${LANG_CZECH} "Skener dokumentů"
LangString gkp_genetix ${LANG_CZECH} "Genetix"
LangString gkp_vision ${LANG_CZECH} "Počítačové vidění"
LangString gkp_navig ${LANG_CZECH} "Navigátor"
LangString gk_shellopen ${LANG_CZECH} "Otevřít"

!insertmacro MUI_LANGUAGE "Spanish"
LangString gkreq ${LANG_SPANISH} "GEDKeeper3 (obligatorio)"
LangString gkscr ${LANG_SPANISH} "Ejemplos de scripts"
LangString gkreg ${LANG_SPANISH} "Registro del sistema"
LangString gklang ${LANG_SPANISH} "Idiomas"
LangString gkplg ${LANG_SPANISH} "Plugins"
LangString gkp_calc ${LANG_SPANISH} "Calculadora de expresiones"
LangString gkp_calendar ${LANG_SPANISH} "Calendario"
LangString gkp_nb ${LANG_SPANISH} "Libro de nombres"
LangString gkp_timeline ${LANG_SPANISH} "Línea de tiempo"
LangString gkp_ts ${LANG_SPANISH} "Búsqueda de texto"
LangString gkp_cl ${LANG_SPANISH} "Juego de la Vida de Conway"
LangString gkp_cloud ${LANG_SPANISH} "Nube de palabras"
LangString gkp_stdreports ${LANG_SPANISH} "Informes estándar"
LangString gkp_docscanner ${LANG_SPANISH} "Escáner de documentos"
LangString gkp_genetix ${LANG_SPANISH} "Genetix"
LangString gkp_vision ${LANG_SPANISH} "Visión por computadora"
LangString gkp_navig ${LANG_SPANISH} "Navegador"
LangString gk_shellopen ${LANG_SPANISH} "Abrir"

!insertmacro MUI_LANGUAGE "Japanese"
LangString gkreq ${LANG_JAPANESE} "GEDKeeper3 (必須)"
LangString gkscr ${LANG_JAPANESE} "スクリプトのサンプル"
LangString gkreg ${LANG_JAPANESE} "システムの登録"
LangString gklang ${LANG_JAPANESE} "言語"
LangString gkplg ${LANG_JAPANESE} "プラグイン"
LangString gkp_calc ${LANG_JAPANESE} "エクスプレッション計算機"
LangString gkp_calendar ${LANG_JAPANESE} "カレンダー"
LangString gkp_nb ${LANG_JAPANESE} "ネームブック"
LangString gkp_timeline ${LANG_JAPANESE} "タイムライン"
LangString gkp_ts ${LANG_JAPANESE} "テキスト検索"
LangString gkp_cl ${LANG_JAPANESE} "コンウェイ・ライフ"
LangString gkp_cloud ${LANG_JAPANESE} "ワードクラウド"
LangString gkp_stdreports ${LANG_JAPANESE} "標準レポート"
LangString gkp_docscanner ${LANG_JAPANESE} "ドキュメントスキャナー"
LangString gkp_genetix ${LANG_JAPANESE} "Genetix"
LangString gkp_vision ${LANG_JAPANESE} "コンピュータビジョン"
LangString gkp_navig ${LANG_JAPANESE} "ナビゲーター"
LangString gk_shellopen ${LANG_JAPANESE} "開く"

!insertmacro MUI_LANGUAGE "Hungarian"
LangString gkreq ${LANG_HUNGARIAN} "GEDKeeper3 (kötelező)"
LangString gkscr ${LANG_HUNGARIAN} "Szkriptminták"
LangString gkreg ${LANG_HUNGARIAN} "Rendszerregisztráció"
LangString gklang ${LANG_HUNGARIAN} "Nyelvek"
LangString gkplg ${LANG_HUNGARIAN} "Bővítmények"
LangString gkp_calc ${LANG_HUNGARIAN} "Kifejezés-kalkulátor"
LangString gkp_calendar ${LANG_HUNGARIAN} "Naptár"
LangString gkp_nb ${LANG_HUNGARIAN} "Névkönyv"
LangString gkp_timeline ${LANG_HUNGARIAN} "Idővonal"
LangString gkp_ts ${LANG_HUNGARIAN} "Szöveges keresés"
LangString gkp_cl ${LANG_HUNGARIAN} "Conway életjátéka"
LangString gkp_cloud ${LANG_HUNGARIAN} "Szófelhő"
LangString gkp_stdreports ${LANG_HUNGARIAN} "Standard jelentések"
LangString gkp_docscanner ${LANG_HUNGARIAN} "Dokumentumszkenner"
LangString gkp_genetix ${LANG_HUNGARIAN} "Genetix"
LangString gkp_vision ${LANG_HUNGARIAN} "Számítógépes látás"
LangString gkp_navig ${LANG_HUNGARIAN} "Navigátor"
LangString gk_shellopen ${LANG_HUNGARIAN} "Megnyitás"

!insertmacro MUI_LANGUAGE "Dutch"
LangString gkreq ${LANG_DUTCH} "GEDKeeper3 (verplicht)"
LangString gkscr ${LANG_DUTCH} "Scriptvoorbeelden"
LangString gkreg ${LANG_DUTCH} "Systeemregistratie"
LangString gklang ${LANG_DUTCH} "Talen"
LangString gkplg ${LANG_DUTCH} "Plug-ins"
LangString gkp_calc ${LANG_DUTCH} "Expressiecalculator"
LangString gkp_calendar ${LANG_DUTCH} "Kalender"
LangString gkp_nb ${LANG_DUTCH} "Naamboek"
LangString gkp_timeline ${LANG_DUTCH} "Tijdlijn"
LangString gkp_ts ${LANG_DUTCH} "Zoeken op tekst"
LangString gkp_cl ${LANG_DUTCH} "Conways Levensspel"
LangString gkp_cloud ${LANG_DUTCH} "Woordwolk"
LangString gkp_stdreports ${LANG_DUTCH} "Standaardrapporten"
LangString gkp_docscanner ${LANG_DUTCH} "Documentscanner"
LangString gkp_genetix ${LANG_DUTCH} "Genetix"
LangString gkp_vision ${LANG_DUTCH} "Computervisie"
LangString gkp_navig ${LANG_DUTCH} "Navigator"
LangString gk_shellopen ${LANG_DUTCH} "Openen"

!insertmacro MUI_LANGUAGE "Afrikaans"
LangString gkreq ${LANG_AFRIKAANS} "GEDKeeper3 (verplig)"
LangString gkscr ${LANG_AFRIKAANS} "Skripvoorbeelde"
LangString gkreg ${LANG_AFRIKAANS} "Stelselregistrasie"
LangString gklang ${LANG_AFRIKAANS} "Tale"
LangString gkplg ${LANG_AFRIKAANS} "Uitbreidings"
LangString gkp_calc ${LANG_AFRIKAANS} "Uitdrukkingsrekenaar"
LangString gkp_calendar ${LANG_AFRIKAANS} "Kalender"
LangString gkp_nb ${LANG_AFRIKAANS} "Naamboek"
LangString gkp_timeline ${LANG_AFRIKAANS} "Tydlyn"
LangString gkp_ts ${LANG_AFRIKAANS} "Tekssoek"
LangString gkp_cl ${LANG_AFRIKAANS} "Conway se lewensspel"
LangString gkp_cloud ${LANG_AFRIKAANS} "Woordwolk"
LangString gkp_stdreports ${LANG_AFRIKAANS} "Standaardverslae"
LangString gkp_docscanner ${LANG_AFRIKAANS} "Dokumentskandeerder"
LangString gkp_genetix ${LANG_AFRIKAANS} "Genetix"
LangString gkp_vision ${LANG_AFRIKAANS} "Rekenaarsig"
LangString gkp_navig ${LANG_AFRIKAANS} "Navigator"
LangString gk_shellopen ${LANG_AFRIKAANS} "Maak oop"

!insertmacro MUI_LANGUAGE "Belarusian"
LangString gkreq ${LANG_BELARUSIAN} "GEDKeeper3 (неабходны)"
LangString gkscr ${LANG_BELARUSIAN} "Прыклады скрыптаў"
LangString gkreg ${LANG_BELARUSIAN} "Рэгістрацыя ў сістэме"
LangString gklang ${LANG_BELARUSIAN} "Мовы"
LangString gkplg ${LANG_BELARUSIAN} "Плагіны"
LangString gkp_calc ${LANG_BELARUSIAN} "Калькулятар выразаў"
LangString gkp_calendar ${LANG_BELARUSIAN} "Каляндар"
LangString gkp_nb ${LANG_BELARUSIAN} "Даведнік імён"
LangString gkp_timeline ${LANG_BELARUSIAN} "Лінія часу"
LangString gkp_ts ${LANG_BELARUSIAN} "Паўнатэкставы пошук"
LangString gkp_cl ${LANG_BELARUSIAN} "Гра «Жыццё Конуэя»"
LangString gkp_cloud ${LANG_BELARUSIAN} "Воблака слоў"
LangString gkp_stdreports ${LANG_BELARUSIAN} "Стандартныя справаздачы"
LangString gkp_docscanner ${LANG_BELARUSIAN} "Сканер дакументаў"
LangString gkp_genetix ${LANG_BELARUSIAN} "Genetix"
LangString gkp_vision ${LANG_BELARUSIAN} "Кампутарны зір"
LangString gkp_navig ${LANG_BELARUSIAN} "Навігатар"
LangString gk_shellopen ${LANG_BELARUSIAN} "Адкрыць"

!insertmacro MUI_LANGUAGE "Icelandic"
LangString gkreq ${LANG_ICELANDIC} "GEDKeeper3 (nauðsynlegt)"
LangString gkscr ${LANG_ICELANDIC} "Skriftudæmi"
LangString gkreg ${LANG_ICELANDIC} "Skráning í kerfi"
LangString gklang ${LANG_ICELANDIC} "Tungumál"
LangString gkplg ${LANG_ICELANDIC} "Viðbætur"
LangString gkp_calc ${LANG_ICELANDIC} "Reiknivél segða"
LangString gkp_calendar ${LANG_ICELANDIC} "Dagatal"
LangString gkp_nb ${LANG_ICELANDIC} "Nafnabók"
LangString gkp_timeline ${LANG_ICELANDIC} "Tímalína"
LangString gkp_ts ${LANG_ICELANDIC} "Textaleit"
LangString gkp_cl ${LANG_ICELANDIC} "Conway-lifsspillið"
LangString gkp_cloud ${LANG_ICELANDIC} "Orðaský"
LangString gkp_stdreports ${LANG_ICELANDIC} "Venjulegar skýrslur"
LangString gkp_docscanner ${LANG_ICELANDIC} "Skanni skjala"
LangString gkp_genetix ${LANG_ICELANDIC} "Genetix"
LangString gkp_vision ${LANG_ICELANDIC} "Tölvusjón"
LangString gkp_navig ${LANG_ICELANDIC} "Flakkari"
LangString gk_shellopen ${LANG_ICELANDIC} "Opna"

!insertmacro MUI_LANGUAGE "Portuguese"
LangString gkreq ${LANG_PORTUGUESE} "GEDKeeper3 (obrigatório)"
LangString gkscr ${LANG_PORTUGUESE} "Exemplos de scripts"
LangString gkreg ${LANG_PORTUGUESE} "Registo no sistema"
LangString gklang ${LANG_PORTUGUESE} "Idiomas"
LangString gkplg ${LANG_PORTUGUESE} "Plugins"
LangString gkp_calc ${LANG_PORTUGUESE} "Calculadora de expressões"
LangString gkp_calendar ${LANG_PORTUGUESE} "Calendário"
LangString gkp_nb ${LANG_PORTUGUESE} "Livro de nomes"
LangString gkp_timeline ${LANG_PORTUGUESE} "Linha temporal"
LangString gkp_ts ${LANG_PORTUGUESE} "Pesquisa de texto"
LangString gkp_cl ${LANG_PORTUGUESE} "Jogo da Vida de Conway"
LangString gkp_cloud ${LANG_PORTUGUESE} "Nuvem de palavras"
LangString gkp_stdreports ${LANG_PORTUGUESE} "Relatórios padrão"
LangString gkp_docscanner ${LANG_PORTUGUESE} "Scanner de documentos"
LangString gkp_genetix ${LANG_PORTUGUESE} "Genetix"
LangString gkp_vision ${LANG_PORTUGUESE} "Visão computacional"
LangString gkp_navig ${LANG_PORTUGUESE} "Navegador"
LangString gk_shellopen ${LANG_PORTUGUESE} "Abrir"

!insertmacro MUI_LANGUAGE "SerbianLatin"
LangString gkreq ${LANG_SERBIANLATIN} "GEDKeeper3 (potreban)"
LangString gkscr ${LANG_SERBIANLATIN} "Primeri skripti"
LangString gkreg ${LANG_SERBIANLATIN} "Registracija u sistemu"
LangString gklang ${LANG_SERBIANLATIN} "Jezici"
LangString gkplg ${LANG_SERBIANLATIN} "Dodaci"
LangString gkp_calc ${LANG_SERBIANLATIN} "Kalkulator izraza"
LangString gkp_calendar ${LANG_SERBIANLATIN} "Kalendar"
LangString gkp_nb ${LANG_SERBIANLATIN} "Knjiga imena"
LangString gkp_timeline ${LANG_SERBIANLATIN} "Vremenska linija"
LangString gkp_ts ${LANG_SERBIANLATIN} "Pretraga teksta"
LangString gkp_cl ${LANG_SERBIANLATIN} "Konvejeva igra života"
LangString gkp_cloud ${LANG_SERBIANLATIN} "Oblak reči"
LangString gkp_stdreports ${LANG_SERBIANLATIN} "Standardni izveštaji"
LangString gkp_docscanner ${LANG_SERBIANLATIN} "Skener dokumenata"
LangString gkp_genetix ${LANG_SERBIANLATIN} "Genetix"
LangString gkp_vision ${LANG_SERBIANLATIN} "Računarski vid"
LangString gkp_navig ${LANG_SERBIANLATIN} "Navigator"
LangString gk_shellopen ${LANG_SERBIANLATIN} "Otvori"

!insertmacro MUI_LANGUAGE "Turkish"
LangString gkreq ${LANG_TURKISH} "GEDKeeper3 (gerekli)"
LangString gkscr ${LANG_TURKISH} "Betik örnekleri"
LangString gkreg ${LANG_TURKISH} "Sistem kaydı"
LangString gklang ${LANG_TURKISH} "Diller"
LangString gkplg ${LANG_TURKISH} "Eklentiler"
LangString gkp_calc ${LANG_TURKISH} "İfade hesaplayıcısı"
LangString gkp_calendar ${LANG_TURKISH} "Takvim"
LangString gkp_nb ${LANG_TURKISH} "İsim defteri"
LangString gkp_timeline ${LANG_TURKISH} "Zaman çizelgesi"
LangString gkp_ts ${LANG_TURKISH} "Metin arama"
LangString gkp_cl ${LANG_TURKISH} "Conway Yaşam Oyunu"
LangString gkp_cloud ${LANG_TURKISH} "Kelime bulutu"
LangString gkp_stdreports ${LANG_TURKISH} "Standart raporlar"
LangString gkp_docscanner ${LANG_TURKISH} "Belge tarayıcı"
LangString gkp_genetix ${LANG_TURKISH} "Genetix"
LangString gkp_vision ${LANG_TURKISH} "Bilgisayarlı görü"
LangString gkp_navig ${LANG_TURKISH} "Gezgin"
LangString gk_shellopen ${LANG_TURKISH} "Aç"

!insertmacro MUI_LANGUAGE "Vietnamese"
LangString gkreq ${LANG_VIETNAMESE} "GEDKeeper3 (bắt buộc)"
LangString gkscr ${LANG_VIETNAMESE} "Ví dụ kịch bản"
LangString gkreg ${LANG_VIETNAMESE} "Đăng ký hệ thống"
LangString gklang ${LANG_VIETNAMESE} "Ngôn ngữ"
LangString gkplg ${LANG_VIETNAMESE} "Plugin"
LangString gkp_calc ${LANG_VIETNAMESE} "Máy tính biểu thức"
LangString gkp_calendar ${LANG_VIETNAMESE} "Lịch"
LangString gkp_nb ${LANG_VIETNAMESE} "Sổ tên"
LangString gkp_timeline ${LANG_VIETNAMESE} "Dòng thời gian"
LangString gkp_ts ${LANG_VIETNAMESE} "Tìm kiếm văn bản"
LangString gkp_cl ${LANG_VIETNAMESE} "Trò chơi Đời của Conway"
LangString gkp_cloud ${LANG_VIETNAMESE} "Đám mây từ"
LangString gkp_stdreports ${LANG_VIETNAMESE} "Báo cáo tiêu chuẩn"
LangString gkp_docscanner ${LANG_VIETNAMESE} "Trình quét tài liệu"
LangString gkp_genetix ${LANG_VIETNAMESE} "Genetix"
LangString gkp_vision ${LANG_VIETNAMESE} "Thị giác máy tính"
LangString gkp_navig ${LANG_VIETNAMESE} "Trình điều hướng"
LangString gk_shellopen ${LANG_VIETNAMESE} "Mở"


; Registry key to check for directory (so if you install again, it will 
; overwrite the old one automatically)
InstallDirRegKey HKLM "Software\GEDKeeper3" "Install_Dir"


; Pages
Page components
Page directory
Page instfiles


function .onInit
    !insertmacro MUI_LANGDLL_DISPLAY
functionEnd

UninstPage uninstConfirm
UninstPage instfiles

Section "$(gkreq)"
    SectionIn RO

    SetOutPath $INSTDIR

    CreateDirectory "$INSTDIR\bin"
    SetOutPath "$INSTDIR\bin"

    File "..\bin\*.*"

    File "..\LICENSE"

    CreateDirectory "$INSTDIR\locales"
    SetOutPath "$INSTDIR\locales"
    File "..\locales\locales.yaml"

    CreateDirectory "$INSTDIR\locales\cultures"
    SetOutPath "$INSTDIR\locales\cultures"
    File "..\locales\cultures\*.*"

    ; common help files
    CreateDirectory "$INSTDIR\locales\help"
    SetOutPath "$INSTDIR\locales\help"
    File "..\locales\help\*.*"
    CreateDirectory "$INSTDIR\locales\help\images"
    SetOutPath "$INSTDIR\locales\help\images"
    File "..\locales\help\images\*.*"

    CreateDirectory "$INSTDIR\plugins"
    SetOutPath "$INSTDIR\plugins"

    SetOutPath "$INSTDIR\plugins\runtimes"
    File /r "..\plugins\runtimes\*.*"

    CreateDirectory "$INSTDIR\samples"
    SetOutPath "$INSTDIR\samples"
    File "..\samples\*.*"

    CreateDirectory "$INSTDIR\themes"
    SetOutPath "$INSTDIR\themes"
    File /r "..\themes\*.*"

    CreateDirectory "$INSTDIR\externals"
    SetOutPath "$INSTDIR\externals"
    File /r "..\externals\*.*"

    CreateDirectory "$INSTDIR\backgrounds"
    SetOutPath "$INSTDIR\backgrounds"
    File /r "..\backgrounds\*.*"

    CreateDirectory "$SMPROGRAMS\GEDKeeper3"
    SetOutPath "$INSTDIR\bin"
    CreateShortCut "$SMPROGRAMS\GEDKeeper3\GEDKeeper3.lnk" "$INSTDIR\bin\GEDKeeper3.exe" "" "$INSTDIR\bin\GEDKeeper3.exe" 0
    CreateShortCut "$DESKTOP\GEDKeeper3.lnk" "$INSTDIR\bin\GEDKeeper3.exe" "" "$INSTDIR\bin\GEDKeeper3.exe" 0

    CreateShortCut "$SMPROGRAMS\GEDKeeper3\Uninstall.lnk" "$INSTDIR\uninstall.exe" "" "$INSTDIR\uninstall.exe" 0

    ; Write the installation path into the registry
    WriteRegStr HKLM SOFTWARE\GEDKeeper3 "Install_Dir" "$INSTDIR"

    ; Write the uninstall keys for Windows
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "DisplayName" "GEDKeeper3"
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "Publisher" "Sergey V. Zhdanovskih"
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "DisplayVersion" "${APP_VER}"
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "DisplayIcon" "$INSTDIR\bin\GEDKeeper3.exe,0"
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "UninstallString" '"$INSTDIR\uninstall.exe"'
    WriteRegDWORD HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "NoModify" 1
    WriteRegDWORD HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3" "NoRepair" 1
    WriteUninstaller "uninstall.exe"
SectionEnd

Section "$(gkscr)"
    CreateDirectory "$INSTDIR\scripts"
    SetOutPath "$INSTDIR\scripts"

    File "..\scripts\*.lua"
SectionEnd

Section "$(gkreg)"
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\App Paths\GEDKeeper3.exe" "" "$INSTDIR\bin\GEDKeeper3.exe"
    WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\App Paths\GEDKeeper3.exe" "Path" "$INSTDIR\bin"

    ; Versioned ProgID: GEDKeeper2 and GEDKeeper3 do not overwrite each other
    WriteRegStr HKCR ".ged" "" "GEDCOM.File.3"
    WriteRegStr HKCR "GEDCOM.File.3" "" "GEDCOM File (GEDKeeper3)"
    WriteRegStr HKCR "GEDCOM.File.3\DefaultIcon" "" "$INSTDIR\bin\GEDKeeper3.exe,0"
    WriteRegStr HKCR "GEDCOM.File.3\shell" "" "open"
    WriteRegStr HKCR "GEDCOM.File.3\shell\open" "" "$(gk_shellopen)"
    WriteRegStr HKCR "GEDCOM.File.3\shell\open\command" "" '$INSTDIR\bin\GEDKeeper3.exe "%1"'
SectionEnd

SectionGroup /e "$(gklang)"
    Section "English"
        SectionIn RO

        SetOutPath "$INSTDIR\locales"
        File "..\locales\english.lng"
        File "..\locales\readme_eng.html"

        CreateDirectory "$INSTDIR\locales\help_enu"
        SetOutPath "$INSTDIR\locales\help_enu"
        File "..\locales\help_enu\*.*"

        CreateDirectory "$INSTDIR\locales\help_enu\images"
        SetOutPath "$INSTDIR\locales\help_enu\images"
        File "..\locales\help_enu\images\*.*"

        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Manual (English).lnk" "$INSTDIR\locales\help_enu\GEDKeeper.html" "" "$INSTDIR\locales\help_enu\GEDKeeper.html" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Bach family (sample).lnk" "$INSTDIR\samples\Bach_Family.ged" "" "$INSTDIR\samples\Bach_Family.ged" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Nehru-Ghandi family (sample).lnk" "$INSTDIR\samples\Nehru-Ghandi_Family.ged" "" "$INSTDIR\samples\Nehru-Ghandi_Family.ged" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Human Mitochondria DNA Haplogroups (sample).lnk" "$INSTDIR\samples\Human_Mitochondria_DNA_Haplogroups.ged" "" "$INSTDIR\samples\Human_Mitochondria_DNA_Haplogroups.ged" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Human Y-chromosome DNA Haplogroups (sample).lnk" "$INSTDIR\samples\Human_Y-chromosome_DNA_Haplogroups.ged" "" "$INSTDIR\samples\Human_Y-chromosome_DNA_Haplogroups.ged" 0
    SectionEnd

    Section "Русский"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\russian.lng"
        File "..\locales\readme_rus.html"
        File "..\locales\holidays_rus.yaml"
        File "..\locales\tips_rus.yaml"

        CreateDirectory "$INSTDIR\locales\help_rus"
        SetOutPath "$INSTDIR\locales\help_rus"
        File "..\locales\help_rus\*.*"

        CreateDirectory "$INSTDIR\locales\help_rus\images"
        SetOutPath "$INSTDIR\locales\help_rus\images"
        File "..\locales\help_rus\images\*.*"

        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Справка (русский).lnk" "$INSTDIR\locales\help_rus\GEDKeeper.html" "" "$INSTDIR\locales\help_rus\GEDKeeper.html" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Род Пушкиных (пример).lnk" "$INSTDIR\samples\Sample_Russia.ged" "" "$INSTDIR\samples\Sample_Russia.ged" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Происхождение Человечества (пример).lnk" "$INSTDIR\samples\Human_Origins.ged" "" "$INSTDIR\samples\Human_Origins.ged" 0
        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Древние царства (пример).lnk" "$INSTDIR\samples\Ancient_Kingdoms.ged" "" "$INSTDIR\samples\Ancient_Kingdoms.ged" 0
    SectionEnd

    Section "Українська"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\ukrainian.lng"

        CreateShortCut "$SMPROGRAMS\GEDKeeper3\Шевченко Тарас Григорович (приклад).lnk" "$INSTDIR\samples\Taras_Shevchenko.ged" "" "$INSTDIR\samples\Taras_Shevchenko.ged" 0
    SectionEnd

    Section "Polski"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\polish.lng"
    SectionEnd

    Section "Français"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\french.lng"
    SectionEnd

    Section "Italiano"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\italian.lng"
    SectionEnd

    Section "Deutsch"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\german.lng"
    SectionEnd

    Section "中文"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Chinese Simplified.lng"
    SectionEnd

    Section "Čeština"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\czech.lng"
    SectionEnd

    Section "Беларуская мова"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Belarusian.lng"
    SectionEnd

    Section "Magyar"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Hungarian.lng"
    SectionEnd

    Section "Íslenska"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Icelandic.lng"
    SectionEnd

    Section "Қазақ"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Kazakh (Cyrillic).lng"
    SectionEnd

    Section "Português"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Portuguese.lng"
    SectionEnd

    Section "Srpski"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Serbian (Latin).lng"
    SectionEnd

    Section "Español"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Spanish.lng"
        File "..\locales\readme_spa.html"

        CreateDirectory "$INSTDIR\locales\help_spa"
        SetOutPath "$INSTDIR\locales\help_spa"
        File "..\locales\help_spa\*.*"

        CreateDirectory "$INSTDIR\locales\help_spa\images"
        SetOutPath "$INSTDIR\locales\help_spa\images"
        File "..\locales\help_spa\images\*.*"
    SectionEnd

    Section "Nederlands"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Dutch.lng"
        File "..\locales\readme_dut.html"
        File "..\locales\tips_dut.yaml"
    SectionEnd

    Section "日本語 (Nihongo)"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Japanese.lng"
    SectionEnd

    Section "Afrikaans"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Afrikaans.lng"
    SectionEnd

    Section "Türk dili"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Turkish.lng"
    SectionEnd

    Section "Tiếng Việt"
        SetOutPath "$INSTDIR\locales"
        File "..\locales\Vietnamese.lng"
    SectionEnd
SectionGroupEnd

SectionGroup /e "$(gkplg)"
    Section "$(gkp_calc)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKCalculatorPlugin.*"
    SectionEnd

    Section "$(gkp_calendar)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKCalendarPlugin.*"
    SectionEnd

    Section "$(gkp_nb)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKNamesBookPlugin.*"
    SectionEnd

    Section "$(gkp_timeline)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKTimeLinePlugin.*"
    SectionEnd

    Section "$(gkp_ts)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\J2N.dll"
        File "..\plugins\Lucene.Net*.dll"
        File "..\plugins\Microsoft.Extensions.Configuration.Abstractions.dll"
        File "..\plugins\Microsoft.Extensions.Primitives.dll"
;        File "..\plugins\Prism.dll"
        File "..\plugins\System.*.dll"
        File "..\plugins\GKTextSearchPlugin.*"
    SectionEnd

    Section "$(gkp_cl)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKLifePlugin.*"
    SectionEnd

    Section "$(gkp_cloud)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKWordsCloudPlugin.*"
    SectionEnd

    Section "$(gkp_stdreports)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKStdReports.*"
    SectionEnd

    Section "$(gkp_docscanner)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKDocScannerPlugin.*"
        File "..\plugins\Tesseract.dll"

        ; Tesseract legacy native libraries (HintPath), probed by bitness subfolder
        SetOutPath "$INSTDIR\plugins\x64"
        File "..\plugins\x64\*.*"

        SetOutPath "$INSTDIR\plugins\x86"
        File "..\plugins\x86\*.*"
    SectionEnd

    Section "$(gkp_genetix)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKGenetixPlugin.*"
        File "..\plugins\GKGenetix.Core.*"
        File "..\plugins\GKGenetix.UI.EtoForms.*"
        File "..\plugins\Newtonsoft.Json.dll"
    SectionEnd

    Section "$(gkp_vision)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKVisionPlugin.*"
        File "..\plugins\OpenCvSharp.dll"

        ; OpenCvSharp probes the application base directory for its native lib
        SetOutPath "$INSTDIR\bin"
        File "..\plugins\OpenCvSharpExtern.dll"
    SectionEnd

;    Section "GEDmill"
;        SetOutPath "$INSTDIR\plugins"
;        File "..\plugins\GEDmillPlugin.*"
;        File "..\plugins\log4net.dll"
;    SectionEnd

    Section "$(gkp_navig)"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKNavigatorPlugin.*"
    SectionEnd

    Section "MCP Server Plugin"
        SetOutPath "$INSTDIR\plugins"
        File "..\plugins\GKMCPPlugin.*"

        File "..\plugins\ZLMKit.dll"
        File "..\plugins\HtmlAgilityPack.dll"
        File "..\plugins\SQLite*.*"
        File "..\plugins\SmartComponents*.*"
        File "..\plugins\Microsoft.ML.*.*"
        File "..\plugins\FastBertTokenizer.dll"

        File "..\plugins\Microsoft*.*"
        File "..\plugins\System*.*"

        SetOutPath "$INSTDIR\plugins\LocalEmbeddingsModel"
        File /r "..\plugins\LocalEmbeddingsModel\*.*"
    SectionEnd
SectionGroupEnd

Section "Uninstall"
    ; Remove registry keys; keep the other GEDKeeper's .ged association intact
    ReadRegStr $R0 HKCR ".ged" ""
    StrCmp $R0 "GEDCOM.File.3" 0 gk3_keep_assoc
    DeleteRegKey HKCR ".ged"
gk3_keep_assoc:
    DeleteRegKey HKCR "GEDCOM.File.3"

    DeleteRegKey HKLM "Software\Microsoft\Windows\CurrentVersion\App Paths\GEDKeeper3.exe"
    DeleteRegKey HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\GEDKeeper3"
    DeleteRegKey HKLM "SOFTWARE\GEDKeeper3"

    ; Remove files and uninstaller
    Delete $INSTDIR\LICENSE

    Delete $INSTDIR\uninstall.exe

    RMDir /r "$INSTDIR\bin"
    RMDir /r "$INSTDIR\backgrounds"
    RMDir /r "$INSTDIR\locales"
    RMDir /r "$INSTDIR\externals"
    RMDir /r "$INSTDIR\scripts"
    RMDir /r "$INSTDIR\plugins"
    RMDir /r "$INSTDIR\samples"
    RMDir /r "$INSTDIR\themes"

    ; Remove shortcuts, if any
    Delete "$SMPROGRAMS\GEDKeeper3\*.*"
    Delete "$DESKTOP\GEDKeeper3.lnk"

    ; Remove directories used
    RMDir "$SMPROGRAMS\GEDKeeper3"
    RMDir "$INSTDIR"
SectionEnd
