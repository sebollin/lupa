# Motor de reparacion de texto en R puro.
# Las tablas de bytes y los codecs "sloppy", las categorias de caracteres, las
# expresiones regulares (badness, el detector de UTF-8, las secuencias con
# perdida, el byte A0) y las funciones de reparacion con su bucle estan
# traducidas de Python a R desde ftfy 6.3.1 (https://github.com/rspeer/python-ftfy;
# __init__.py, badness.py, chardata.py, fixes.py, bad_codecs/sloppy.py,
# bad_codecs/utf8_variants.py), copyright 2023 Robyn Speer, bajo la licencia
# Apache-2.0. Este archivo esta
# MODIFICADO respecto de esas fuentes: traducido a R y adaptado a lupa por
# Sebastian Lucas. El aviso completo esta en inst/COPYRIGHTS.
# Las tablas son literales congelados; no dependen de iconv en tiempo de carga.

.ftfy_tablas_bytes <- list(
  latin.1 = c(c(128, 129, 130, 131, 132, 133, 134, 135, 136, 137, 138, 139, 140, 141, 142, 143, 144, 145, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155, 156, 157, 158, 159, 160, 161, 162, 163, 164, 165, 166, 167, 168, 169, 170, 171, 172, 173, 174, 175, 176, 177, 178, 179, 180, 181, 182, 183, 184, 185, 186, 187, 188, 189, 190, 191, 192, 193, 194, 195, 196, 197, 198, 199, 200, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 221, 222, 223, 224, 225, 226, 227, 228, 229, 230, 231, 232, 233, 234, 235, 236, 237, 238, 239, 240, 241, 242, 243, 244, 245, 246, 247, 248, 249, 250, 251, 252, 253, 254, 255)),
  sloppy.windows.1252 = c(c(8364, 129, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, 352, 8249, 338, 141, 381, 143, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 732, 8482, 353, 8250, 339, 157, 382, 376, 160, 161, 162, 163, 164, 165, 166, 167, 168, 169, 170, 171, 172, 173, 174, 175, 176, 177, 178, 179, 180, 181, 182, 183, 184, 185, 186, 187, 188, 189, 190, 191, 192, 193, 194, 195, 196, 197, 198, 199, 200, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 221, 222, 223, 224, 225, 226, 227, 228, 229, 230, 231, 232, 233, 234, 235, 236, 237, 238, 239, 240, 241, 242, 243, 244, 245, 246, 247, 248, 249, 250, 251, 252, 253, 254, 255)),
  sloppy.windows.1251 = c(c(1026, 1027, 8218, 1107, 8222, 8230, 8224, 8225, 8364, 8240, 1033, 8249, 1034, 1036, 1035, 1039, 1106, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 152, 8482, 1113, 8250, 1114, 1116, 1115, 1119, 160, 1038, 1118, 1032, 164, 1168, 166, 167, 1025, 169, 1028, 171, 172, 173, 174, 1031, 176, 177, 1030, 1110, 1169, 181, 182, 183, 1105, 8470, 1108, 187, 1112, 1029, 1109, 1111, 1040, 1041, 1042, 1043, 1044, 1045, 1046, 1047, 1048, 1049, 1050, 1051, 1052, 1053, 1054, 1055, 1056, 1057, 1058, 1059, 1060, 1061, 1062, 1063, 1064, 1065, 1066, 1067, 1068, 1069, 1070, 1071, 1072, 1073, 1074, 1075, 1076, 1077, 1078, 1079, 1080, 1081, 1082, 1083, 1084, 1085, 1086, 1087, 1088, 1089, 1090, 1091, 1092, 1093, 1094, 1095, 1096, 1097, 1098, 1099, 1100, 1101, 1102, 1103)),
  sloppy.windows.1250 = c(c(8364, 129, 8218, 131, 8222, 8230, 8224, 8225, 136, 8240, 352, 8249, 346, 356, 381, 377, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 152, 8482, 353, 8250, 347, 357, 382, 378, 160, 711, 728, 321, 164, 260, 166, 167, 168, 169, 350, 171, 172, 173, 174, 379, 176, 177, 731, 322, 180, 181, 182, 183, 184, 261, 351, 187, 317, 733, 318, 380, 340, 193, 194, 258, 196, 313, 262, 199, 268, 201, 280, 203, 282, 205, 206, 270, 272, 323, 327, 211, 212, 336, 214, 215, 344, 366, 218, 368, 220, 221, 354, 223, 341, 225, 226, 259, 228, 314, 263, 231, 269, 233, 281, 235, 283, 237, 238, 271, 273, 324, 328, 243, 244, 337, 246, 247, 345, 367, 250, 369, 252, 253, 355, 729)),
  sloppy.windows.1253 = c(c(8364, 129, 8218, 402, 8222, 8230, 8224, 8225, 136, 8240, 138, 8249, 140, 141, 142, 143, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 152, 8482, 154, 8250, 156, 157, 158, 159, 160, 901, 902, 163, 164, 165, 166, 167, 168, 169, 170, 171, 172, 173, 174, 8213, 176, 177, 178, 179, 900, 181, 182, 183, 904, 905, 906, 187, 908, 189, 910, 911, 912, 913, 914, 915, 916, 917, 918, 919, 920, 921, 922, 923, 924, 925, 926, 927, 928, 929, 210, 931, 932, 933, 934, 935, 936, 937, 938, 939, 940, 941, 942, 943, 944, 945, 946, 947, 948, 949, 950, 951, 952, 953, 954, 955, 956, 957, 958, 959, 960, 961, 962, 963, 964, 965, 966, 967, 968, 969, 970, 971, 972, 973, 974, 255)),
  sloppy.windows.1254 = c(c(8364, 129, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, 352, 8249, 338, 141, 142, 143, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 732, 8482, 353, 8250, 339, 157, 158, 376, 160, 161, 162, 163, 164, 165, 166, 167, 168, 169, 170, 171, 172, 173, 174, 175, 176, 177, 178, 179, 180, 181, 182, 183, 184, 185, 186, 187, 188, 189, 190, 191, 192, 193, 194, 195, 196, 197, 198, 199, 200, 201, 202, 203, 204, 205, 206, 207, 286, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 304, 350, 223, 224, 225, 226, 227, 228, 229, 230, 231, 232, 233, 234, 235, 236, 237, 238, 239, 287, 241, 242, 243, 244, 245, 246, 247, 248, 249, 250, 251, 252, 305, 351, 255)),
  sloppy.windows.1257 = c(c(8364, 129, 8218, 131, 8222, 8230, 8224, 8225, 136, 8240, 138, 8249, 140, 168, 711, 184, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 152, 8482, 154, 8250, 156, 175, 731, 159, 160, 161, 162, 163, 164, 165, 166, 167, 216, 169, 342, 171, 172, 173, 174, 198, 176, 177, 178, 179, 180, 181, 182, 183, 248, 185, 343, 187, 188, 189, 190, 230, 260, 302, 256, 262, 196, 197, 280, 274, 268, 201, 377, 278, 290, 310, 298, 315, 352, 323, 325, 211, 332, 213, 214, 215, 370, 321, 346, 362, 220, 379, 381, 223, 261, 303, 257, 263, 228, 229, 281, 275, 269, 233, 378, 279, 291, 311, 299, 316, 353, 324, 326, 243, 333, 245, 246, 247, 371, 322, 347, 363, 252, 380, 382, 729)),
  iso.8859.2 = c(c(128, 129, 130, 131, 132, 133, 134, 135, 136, 137, 138, 139, 140, 141, 142, 143, 144, 145, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155, 156, 157, 158, 159, 160, 260, 728, 321, 164, 317, 346, 167, 168, 352, 350, 356, 377, 173, 381, 379, 176, 261, 731, 322, 180, 318, 347, 711, 184, 353, 351, 357, 378, 733, 382, 380, 340, 193, 194, 258, 196, 313, 262, 199, 268, 201, 280, 203, 282, 205, 206, 270, 272, 323, 327, 211, 212, 336, 214, 215, 344, 366, 218, 368, 220, 221, 354, 223, 341, 225, 226, 259, 228, 314, 263, 231, 269, 233, 281, 235, 283, 237, 238, 271, 273, 324, 328, 243, 244, 337, 246, 247, 345, 367, 250, 369, 252, 253, 355, 729)),
  macroman = c(c(196, 197, 199, 201, 209, 214, 220, 225, 224, 226, 228, 227, 229, 231, 233, 232, 234, 235, 237, 236, 238, 239, 241, 243, 242, 244, 246, 245, 250, 249, 251, 252, 8224, 176, 162, 163, 167, 8226, 182, 223, 174, 169, 8482, 180, 168, 8800, 198, 216, 8734, 177, 8804, 8805, 165, 181, 8706, 8721, 8719, 960, 8747, 170, 186, 937, 230, 248, 191, 161, 172, 8730, 402, 8776, 8710, 171, 187, 8230, 160, 192, 195, 213, 338, 339, 8211, 8212, 8220, 8221, 8216, 8217, 247, 9674, 255, 376, 8260, 8364, 8249, 8250, 64257, 64258, 8225, 183, 8218, 8222, 8240, 194, 202, 193, 203, 200, 205, 206, 207, 204, 211, 212, 63743, 210, 218, 219, 217, 305, 710, 732, 175, 728, 729, 730, 184, 733, 731, 711)),
  cp437 = c(c(199, 252, 233, 226, 228, 224, 229, 231, 234, 235, 232, 239, 238, 236, 196, 197, 201, 230, 198, 244, 246, 242, 251, 249, 255, 214, 220, 162, 163, 165, 8359, 402, 225, 237, 243, 250, 241, 209, 170, 186, 191, 8976, 172, 189, 188, 161, 171, 187, 9617, 9618, 9619, 9474, 9508, 9569, 9570, 9558, 9557, 9571, 9553, 9559, 9565, 9564, 9563, 9488, 9492, 9524, 9516, 9500, 9472, 9532, 9566, 9567, 9562, 9556, 9577, 9574, 9568, 9552, 9580, 9575, 9576, 9572, 9573, 9561, 9560, 9554, 9555, 9579, 9578, 9496, 9484, 9608, 9604, 9612, 9616, 9600, 945, 223, 915, 960, 931, 963, 181, 964, 934, 920, 937, 948, 8734, 966, 949, 8745, 8801, 177, 8805, 8804, 8992, 8993, 247, 8776, 176, 8729, 183, 8730, 8319, 178, 9632, 160))
)
.ftfy_tablas_bytes <- lapply(.ftfy_tablas_bytes, as.integer)
# La tabla koi8-r es una extension de lupa para el issue #231 de ftfy.
.ftfy_tablas_bytes$koi8.r <- as.integer(c(
  9472, 9474, 9484, 9488, 9492, 9496, 9500, 9508, 9516, 9524, 9532,
  9600, 9604, 9608, 9612, 9616, 9617, 9618, 9619, 8992, 9632, 8729,
  8730, 8776, 8804, 8805, 160, 8993, 176, 178, 183, 247, 9552, 9553,
  9554, 1105, 9555, 9556, 9557, 9558, 9559, 9560, 9561, 9562, 9563,
  9564, 9565, 9566, 9567, 9568, 9569, 1025, 9570, 9571, 9572, 9573,
  9574, 9575, 9576, 9577, 9578, 9579, 9580, 169, 1102, 1072, 1073,
  1094, 1076, 1077, 1092, 1075, 1093, 1080, 1081, 1082, 1083, 1084,
  1085, 1086, 1087, 1103, 1088, 1089, 1090, 1091, 1078, 1074, 1100,
  1099, 1079, 1096, 1101, 1097, 1095, 1098, 1070, 1040, 1041, 1062,
  1044, 1045, 1060, 1043, 1061, 1048, 1049, 1050, 1051, 1052, 1053,
  1054, 1055, 1071, 1056, 1057, 1058, 1059, 1046, 1042, 1068, 1067,
  1047, 1064, 1069, 1065, 1063, 1066
))
names(.ftfy_tablas_bytes) <- c(
  "latin-1", "sloppy-windows-1252", "sloppy-windows-1251",
  "sloppy-windows-1250", "sloppy-windows-1253", "sloppy-windows-1254",
  "sloppy-windows-1257", "iso-8859-2", "macroman", "cp437", "koi8-r"
)

# Una continuacion UTF-8 mal leida puede conservarse como C1/Latin-1 o como
# el punto Unicode que Windows-1252 asigna al mismo byte. La tabla congelada ya
# contiene esa correspondencia: derivar el conjunto evita omitir un miembro al
# ampliar la lista de bytes que el reparador acepta.
.ftfy_representaciones_continuacion <- {
  bytes <- 0x80L:0xBFL
  unique(c(
    bytes,
    .ftfy_tablas_bytes[["sloppy-windows-1252"]][seq_along(bytes)]
  ))
}

.ftfy_categorias <- list(
  common = "\u00a0\u00ad\u00b7\u00b4\u2013\u2014\u2015\u2026\u2019",
  c1 = "\u0080-\u009f",
  bad = paste0("\u00a6\u00a4\u00a8\u00ac\u00af\u00b8\u0192\u02c6\u02c7", "\u02d8\u02db\u02dc\u2020\u2021\u2030\u2310\u25ca\ufffd", "\u00aa\u00ba"),
  law = "\u00b6\u00a7",
  currency = "\u00a2\u00a3\u00a5\u20a7\u20ac",
  start_punctuation = "\u00a1\u00ab\u00bf\u00a9\u0384\u0385\u2018\u201a\u201c\u201e\u2022\u2039\uf8ff",
  end_punctuation = "\u00ae\u00bb\u02dd\u201d\u203a\u2122",
  numeric = "\u00b2\u00b3\u00b9\u00b1\u00bc\u00bd\u00be\u00d7\u00b5\u00f7\u2044\u2202\u2206\u220f\u2211\u221a\u221e\u2229\u222b\u2248\u2260\u2261\u2264\u2265\u2116",
  kaomoji = "\u00d2-\u00d6\u00d9-\u00dc\u00f2-\u00f6\u00f8-\u00fc\u0150\u014c\u016a\u0172\u00b0",
  upper_accented = "\u00c0-\u00d1\u00d8\u00dc\u00dd\u0102\u0100\u0104\u0106\u010c\u010e\u0110\u0118\u011a\u0112\u0116\u011e\u0122\u0130\u012a\u0136\u0139\u013d\u0141\u013b\u0143\u0147\u0145\u0152\u0158\u015a\u015e\u0160\u0162\u0164\u016e\u0170\u0178\u0179\u017b\u017d\u0490",
  lower_accented = "\u00df\u00e0-\u00f1\u0103\u0105\u0101\u0107\u010d\u010f\u0111\u0119\u011b\u0113\u0117\u011f\u0123\u012f\u012b\u0137\u013a\u013e\u0142\u013c\u0153\u0155\u015b\u015f\u0161\u0165\u00fc\u017a\u017c\u017e\u0491\ufb01\ufb02",
  upper_common = "\u00de\u0391-\u03a9\u0386\u0388\u0389\u038a\u038c\u038e\u038f\u03aa\u03ab\u0401-\u042f",
  lower_common = "\u03b1-\u03c9\u03ac\u03ad\u03ae\u03af\u03b0\u0430-\u045f",
  box = "\u2502\u250c\u2510\u2518\u251c\u2524\u252c\u253c\u2550-\u256c\u2580\u2584\u2588\u258c\u2590\u2591\u2592\u2593"
)
.ftfy_re_cat <- function(...) {
  claves <- list(...)
  paste0("[", paste0(unlist(.ftfy_categorias[unlist(claves)]), collapse = ""), "]")
}
.ftfy_badness_alternatives <- c(
  .ftfy_re_cat("c1"),
  paste0(.ftfy_re_cat("bad", "lower_accented", "upper_accented", "box",
                       "start_punctuation", "end_punctuation", "currency",
                       "numeric", "law"), .ftfy_re_cat("bad")),
  paste0("[a-zA-Z]", .ftfy_re_cat("lower_common", "upper_common"),
         .ftfy_re_cat("bad")),
  paste0(.ftfy_re_cat("bad"), .ftfy_re_cat("lower_accented", "upper_accented",
                                                   "box", "start_punctuation",
                                                   "end_punctuation", "currency",
                                                   "numeric", "law")),
  paste0(.ftfy_re_cat("lower_accented", "lower_common", "box", "end_punctuation",
                      "currency", "numeric"), .ftfy_re_cat("upper_accented")),
  paste0(.ftfy_re_cat("box", "end_punctuation", "currency", "numeric"),
         .ftfy_re_cat("lower_accented")),
  paste0(.ftfy_re_cat("lower_accented", "box", "end_punctuation"),
         .ftfy_re_cat("currency")),
  paste0("\\s", .ftfy_re_cat("upper_accented"), .ftfy_re_cat("currency")),
  paste0(.ftfy_re_cat("upper_accented", "box"), .ftfy_re_cat("numeric", "law")),
  paste0(.ftfy_re_cat("lower_accented", "upper_accented", "box", "currency",
                      "end_punctuation"), .ftfy_re_cat("start_punctuation"),
         .ftfy_re_cat("numeric")),
  paste0(.ftfy_re_cat("lower_accented", "upper_accented", "currency", "numeric",
                      "box", "law"), .ftfy_re_cat("end_punctuation"),
         .ftfy_re_cat("start_punctuation")),
  paste0(.ftfy_re_cat("currency", "numeric", "box"), .ftfy_re_cat("start_punctuation")),
  paste0("[a-z]", .ftfy_re_cat("upper_accented"),
         .ftfy_re_cat("start_punctuation", "currency")),
  paste0(.ftfy_re_cat("box"), .ftfy_re_cat("kaomoji")),
  paste0(.ftfy_re_cat("lower_accented", "upper_accented", "currency", "numeric",
                      "start_punctuation", "end_punctuation", "law"),
         .ftfy_re_cat("box")),
  paste0(.ftfy_re_cat("box"), .ftfy_re_cat("end_punctuation")),
  paste0(.ftfy_re_cat("lower_accented", "upper_accented"),
         .ftfy_re_cat("start_punctuation", "end_punctuation"), "\\w"),
  "[\u0152\u0153][^A-Za-z]",
  paste0(.ftfy_re_cat("upper_accented"), "\u00b0"),
  paste0("[\u00c2\u00c3\u00ce\u00d0][\u20ac\u0153\u0160\u0161\u00a2\u00a3\u0178\u017e\\xa0\\xad\u00ae\u00a9\u00b0\u00b7\u00bb",
         .ftfy_categorias$start_punctuation, .ftfy_categorias$end_punctuation,
         "\u2013\u2014\u00b4]"),
  "\u00d7[\u00b2\u00b3]"
)
.ftfy_badness_alternatives <- c(
  .ftfy_badness_alternatives,
  paste0("[\u00d8\u00d9][", .ftfy_categorias$common, .ftfy_categorias$currency,
         .ftfy_categorias$bad, .ftfy_categorias$numeric,
         .ftfy_categorias$start_punctuation, "\u0178\u0160\u00ae\u00b0\u00b5\u00bb][\u00d8\u00d9][",
         .ftfy_categorias$common, .ftfy_categorias$currency,
         .ftfy_categorias$bad, .ftfy_categorias$numeric,
         .ftfy_categorias$start_punctuation, "\u0178\u0160\u00ae\u00b0\u00b5\u00bb]"),
  "\u00e0[\u00b2\u00b5\u00b9\u00bc\u00bd\u00be]",
  "\u221a[\u00b1\u2202\u2020\u2260\u00ae\u2122\u00b4\u2264\u2265\u00a5\u00b5\u00f8]",
  "\u2248[\u00b0\u00a2]",
  "\u201a\u00c4[\u00ec\u00ee\u00ef\u00f2\u00f4\u00fa\u00f9\u00fb\u2020\u00b0\u00a2\u03c0]",
  "\u201a[\u00e2\u00f3][\u00e0\u00e4\u00b0\u00ea]",
  "\u0432\u0402",
  paste0("[\u0412\u0413\u0420\u0421][", .ftfy_categorias$c1, .ftfy_categorias$bad,
         .ftfy_categorias$start_punctuation, .ftfy_categorias$end_punctuation,
         .ftfy_categorias$currency, "\u00b0\u00b5][\u0412\u0413\u0420\u0421]"),
  "\u0413\u045e\u0412\u0402\u0412.[A-Za-z ]",
  "\u00c3[\\xa0\u00a1]",
  "[a-z]\\s?[\u00c3\u00c2][ ]",
  "^[\u00c3\u00c2][ ]",
  paste0("[a-z.,?!", .ftfy_categorias$end_punctuation, "]\u00c2[",
         " ", .ftfy_categorias$start_punctuation, .ftfy_categorias$end_punctuation, "]"),
  "\u03b2\u20ac[\u2122\\xa0\u0386\\xad\u00ae\u00b0]",
  paste0("[\u0392\u0393\u039e\u039f][", .ftfy_categorias$c1, .ftfy_categorias$bad,
         .ftfy_categorias$start_punctuation, .ftfy_categorias$end_punctuation,
         .ftfy_categorias$currency, "\u00b0][\u0392\u0393\u039e\u039f]"),
  "\u0101\u20ac"
)
.ftfy_badness_re_ftfy <- paste0(
  "(*UTF)(*UCP)", paste(.ftfy_badness_alternatives, collapse = "|")
)
# Los pares de bytes de una letra armenia leidos como Windows-1252 o latin-1:
# mayusculas D4 B1-BF y D5 80-96, minusculas D5 A1-BF y D6 80-87. Cada segundo
# byte puede haber quedado como su caracter de Windows-1252 o como el control
# C1 de igual numero. Ningun caracter de las clases es ASCII, asi que ninguno
# tiene significado especial dentro de los corchetes.
.ftfy_regla_armenio <- local({
  tabla <- .ftfy_tablas_bytes[["sloppy-windows-1252"]]
  clase <- function(bytes) {
    codigos <- unique(c(bytes, tabla[bytes - 0x7FL]))
    paste0("[", paste(intToUtf8(codigos, multiple = TRUE), collapse = ""), "]")
  }
  par <- paste0(
    "\u00d4", clase(0xB1L:0xBFL), "|",
    "\u00d5", clase(c(0x80L:0x96L, 0xA1L:0xBFL)), "|",
    "\u00d6", clase(0x80L:0x87L)
  )
  paste0("(?:", par, "){2}")
})
# Correcciones deliberadas sobre ftfy 6.3.1: la regla de inicio funciona
# tambien al principio de la cadena, la regla de caja reconoce cirilico comun
# para KOI8-R y la secuencia especifica de a-circunflejo evita una regla amplia.
.ftfy_badness_extensiones <- c(
  paste0("(?:^|\\s)", .ftfy_re_cat("upper_accented"),
         .ftfy_re_cat("currency"), "\\w"),
  paste0(.ftfy_re_cat("lower_common", "upper_common", "lower_accented",
                      "upper_accented", "currency", "numeric"),
         .ftfy_re_cat("box")),
  paste0("\u00e2", .ftfy_re_cat("common"),
         .ftfy_re_cat("start_punctuation", "end_punctuation", "currency",
                      "numeric", "common")),
  # La u y la i con breve (C5 AD y C4 AD, el esperanto "anka\u016d") leidas
  # como latin-1 son una A mayuscula con anillo o con dieresis seguida de un
  # guion blando, y ninguna regla las reconocia: el plan borraba el guion como
  # un invisible mas y la letra quedaba rota sin hallazgo. Se las reconoce solo
  # detras de una minuscula, donde la letra que sale, tambien minuscula, sigue
  # la palabra. Detras de una mayuscula el mismo par es una palabra en
  # mayusculas cortada por un guion blando legitimo ("P\u00c5" + guion +
  # "SKE"), y por eso "E" + par + "ropo" sigue sin reconocerse. La letra de dos
  # bytes con espacio duro como segundo byte (la S con caron, C5 A0) no tiene un
  # contexto asi: "\u00c5" + espacio duro + una palabra es tambien texto
  # noruego o sueco bien escrito.
  "[\u00c4\u00c5](?<=\\p{Ll}.)\u00ad",
  # El armenio (U+0531 a U+0587: un byte inicial D4, D5 o D6 y uno de
  # continuacion) leido como Windows-1252 o latin-1 es una O mayuscula con
  # circunflejo, tilde o dieresis seguida de un signo, y ninguna regla lo
  # reconocia: "\u00d5" + guion blando + "\u00d5\u00a1\u00d5\u00b9" (U+056D
  # U+0561 U+0579) quedaba sin hallazgo y el plan borraba el guion blando como un
  # invisible mas, y la palabra ya no se podia reparar. Como la regla arabe de
  # ftfy, se piden dos letras seguidas, y solo los pares que forman una letra
  # armenia: un texto bien escrito no pone dos veces seguidas una de esas O
  # delante de un signo, y con el par que da un acento hebreo o una letra del
  # suplemento cirilico ("\u00d6" + apostrofo tipografico, "\u00d6" + guion
  # blando, "\u00d4" + apostrofo) el texto bien escrito es lo mas probable. El
  # espacio duro tampoco entra: ninguna letra armenia lo tiene como segundo
  # byte, y "SN\u00d6" + espacio duro + "\u00d6" + espacio duro es sueco. Una
  # letra sola en su celda queda como las otras letras sueltas.
  .ftfy_regla_armenio
)
# Lo que la expresion de ftfy toma por mojibake y es texto bien escrito. Una
# posicion donde empieza alguno de estos tramos no cuenta como evidencia,
# aunque alguna regla empiece ahi:
#   - una A mayuscula con tilde seguida de un caracter de A0 a BF que, leido
#     como segundo byte, daria una minuscula ("IRM\u00c3" + espacio duro +
#     "DE" saldria "IRM\u00e0DE"), detras de dos mayusculas y sin una
#     minuscula despues, o detras de una mayuscula y antes de otra. El
#     mojibake de esas minusculas va pegado a minusculas ("XIX\u00c3\u00a8me")
#     o detras de una sola mayuscula ("D\u00c3\u00a9fense"). Si lo que sigue
#     a la A es un espacio duro, detras de dos mayusculas no cuenta aunque
#     despues venga una minuscula: separa la palabra en mayusculas de la
#     siguiente ("IRM\u00c3" + espacio duro + "da Silva").
#   - el ordinal femenino o masculino detras de un caracter ASCII ("3\u00ba"
#     antes de una comilla): como segundo byte necesitaria un byte inicial
#     delante, y un caracter ASCII no lo es.
# Valen tambien para la regla base de las pasadas siguientes: despues de una
# reparacion por subcadenas, "MA\u00c3\u0087\u00c3\u0083" + espacio duro ya
# era "MA\u00c7\u00c3" + espacio duro, y la pasada siguiente lo llevaba a
# "MA\u00c7\u00e0".
.ftfy_badness_exclusiones <- c(
  paste0(
    "\u00c3(?:(?<=\\p{Lu}\\p{Lu}\u00c3)(?:\u00a0|[\u00a0-\u00b6\u00b8-\u00bf](?!\\p{Ll}))",
    "|(?<=\\p{Lu}\u00c3)[\u00a0-\u00b6\u00b8-\u00bf](?=\\p{Lu}))"
  ),
  "[\u00aa\u00ba](?<=[\\x00-\\x7f].)"
)
# La regla base (la de ftfy, que usan las pasadas siguientes) y la completa
# (con las extensiones) comparten el mismo prefijo de exclusiones.
.ftfy_badness_prefijo <- paste0(
  "(*UTF)(*UCP)(?!", paste(.ftfy_badness_exclusiones, collapse = "|"), ")"
)
.ftfy_badness_cuerpo_ftfy <- substring(
  .ftfy_badness_re_ftfy, nchar("(*UTF)(*UCP)") + 1L
)
.ftfy_badness_re_base <- paste0(
  .ftfy_badness_prefijo, "(?:", .ftfy_badness_cuerpo_ftfy, ")"
)
.ftfy_badness_re <- paste0(
  .ftfy_badness_prefijo, "(?:", .ftfy_badness_cuerpo_ftfy, "|",
  paste(.ftfy_badness_extensiones, collapse = "|"), ")"
)
.ftfy_utf8_detector_re <-
  "(?<![\u0080-\u00bf\u0104\u00c6\u013d\u0141\u00d8\u0156\u015a\u0160\u015e\u0164\u0178\u0179\u017d\u017b\u0152\u0105\u00e6\u0192\u013e\u0142\u00f8\u0157\u015b\u0161\u015f\u0165\u017a\u017e\u017c\u0153\u02c6\u02c7\u02d8\u02db\u02dc\u02dd\u0384\u0385\u0386\u0388\u0389\u038a\u038c\u038e\u038f\u0401\u0402\u0403\u0404\u0405\u0406\u0407\u0408\u0409\u040a\u040b\u040c\u040e\u040f\u0451\u0452\u0453\u0454\u0455\u0456\u0457\u0458\u0459\u045a\u045b\u045c\u045e\u045f\u0490\u0491\u2020\u2021\u2030\u2039\u203a\u20ac\u2116\u2122])([\u0102\u00c2\u00c4\u0100\u00c5\u00c3\u00c6\u0106\u010c\u00c7\u010e\u0110\u00c9\u011a\u00ca\u00cb\u0116\u00c8\u0112\u0118\u00d0\u011e\u0122\u00cd\u00ce\u00cf\u0130\u00cc\u012a\u0136\u0139\u013b\u0141\u0143\u0147\u0145\u00d1\u00d3\u00d4\u00d6\u0150\u00d2\u014c\u00d8\u00d5\u0158\u015a\u0160\u015e\u0162\u00de\u00da\u00db\u00dc\u0170\u00d9\u016a\u0172\u016e\u00dd\u0179\u017d\u017b\u00df\u00d7\u0392\u0393\u0394\u0395\u0396\u0397\u0398\u0399\u039a\u039b\u039c\u039d\u039e\u039f\u03a0\u03a1\u03a3\u03a4\u03a5\u03a6\u03a7\u03a8\u03a9\u03aa\u03ab\u03ac\u03ad\u03ae\u03af\u0412\u0413\u0414\u0415\u0416\u0417\u0418\u0419\u041a\u041b\u041c\u041d\u041e\u041f\u0420\u0421\u0422\u0423\u0424\u0425\u0426\u0427\u0428\u0429\u042a\u042b\u042c\u042d\u042e\u042f][\u0080-\u00bf\u0104\u00c6\u013d\u0141\u00d8\u0156\u015a\u0160\u015e\u0164\u0178\u0179\u017d\u017b\u0152\u0105\u00e6\u0192\u013e\u0142\u00f8\u0157\u015b\u0161\u015f\u0165\u017a\u017e\u017c\u0153\u02c6\u02c7\u02d8\u02db\u02dc\u02dd\u0384\u0385\u0386\u0388\u0389\u038a\u038c\u038e\u038f\u0401\u0402\u0403\u0404\u0405\u0406\u0407\u0408\u0409\u040a\u040b\u040c\u040e\u040f\u0451\u0452\u0453\u0454\u0455\u0456\u0457\u0458\u0459\u045a\u045b\u045c\u045e\u045f\u0490\u0491\u2013\u2014\u2015\u2018\u2019\u201a\u201c\u201d\u201e\u2020\u2021\u2022\u2026\u2030\u2039\u203a\u20ac\u2116\u2122]|[\u00e1\u0103\u00e2\u00e4\u00e0\u0101\u0105\u00e5\u00e3\u00e6\u0107\u010d\u00e7\u010f\u00e9\u011b\u00ea\u00eb\u0117\u00e8\u0113\u0119\u0119\u0123\u00ed\u00ee\u00ef\u00ec\u012b\u012f\u0137\u013a\u013c\u0155\u017a\u03b0\u03b1\u03b2\u03b3\u03b4\u03b5\u03b6\u03b7\u03b8\u03b9\u03ba\u03bb\u03bc\u03bd\u03be\u03bf\u0430\u0431\u0432\u0433\u0434\u0435\u0436\u0437\u0438\u0439\u043a\u043b\u043c\u043d\u043e\u043f][\u0080-\u00bf\u0104\u00c6\u013d\u0141\u00d8\u0156\u015a\u0160\u015e\u0164\u0178\u0179\u017d\u017b\u0152\u0105\u00e6\u0192\u013e\u0142\u00f8\u0157\u015b\u0161\u015f\u0165\u017a\u017e\u017c\u0153\u02c6\u02c7\u02d8\u02db\u02dc\u02dd\u0384\u0385\u0386\u0388\u0389\u038a\u038c\u038e\u038f\u0401\u0402\u0403\u0404\u0405\u0406\u0407\u0408\u0409\u040a\u040b\u040c\u040e\u040f\u0451\u0452\u0453\u0454\u0455\u0456\u0457\u0458\u0459\u045a\u045b\u045c\u045e\u045f\u0490\u0491\u2013\u2014\u2015\u2018\u2019\u201a\u201c\u201d\u201e\u2020\u2021\u2022\u2026\u2030\u2039\u203a\u20ac\u2116\u2122]{2}|[\u0111\u00f0\u011f\u00f3\u0161\u03c0\u03c3\u0440\u0443][\u0080-\u00bf\u0104\u00c6\u013d\u0141\u00d8\u0156\u015a\u0160\u015e\u0164\u0178\u0179\u017d\u017b\u0152\u0105\u00e6\u0192\u013e\u0142\u00f8\u0157\u015b\u0161\u015f\u0165\u017a\u017e\u017c\u0153\u02c6\u02c7\u02d8\u02db\u02dc\u02dd\u0384\u0385\u0386\u0388\u0389\u038a\u038c\u038e\u038f\u0401\u0402\u0403\u0404\u0405\u0406\u0407\u0408\u0409\u040a\u040b\u040c\u040e\u040f\u0451\u0452\u0453\u0454\u0455\u0456\u0457\u0458\u0459\u045a\u045b\u045c\u045e\u045f\u0490\u0491\u2013\u2014\u2015\u2018\u2019\u201a\u201c\u201d\u201e\u2020\u2021\u2022\u2026\u2030\u2039\u203a\u20ac\u2116\u2122]{3})+"
.ftfy_es_mojibake <- function(x, usar_extensiones = TRUE) {
  if (!length(x) || is.na(x) || !nzchar(x)) return(FALSE)
  # Todas las categor\u00edas de badness de ftfy contienen al menos un car\u00e1cter
  # no ASCII. Evitar la expresi\u00f3n completa en texto ASCII mantiene barato el
  # perfilado de columnas grandes sin cambiar el predicado.
  if (!grepl("[^\\x00-\\x7f]", x, perl = TRUE)) return(FALSE)
  patron <- if (isTRUE(usar_extensiones)) .ftfy_badness_re else .ftfy_badness_re_base
  grepl(patron, x, perl = TRUE)
}
.ftfy_mascara_mojibake <- function(x, usar_extensiones = TRUE) {
  salida <- rep(FALSE, length(x))
  presentes <- !is.na(x) & nzchar(x)
  if (!any(presentes)) return(salida)
  indices <- which(presentes)
  no_ascii <- grepl(
    "[^\\x00-\\x7f]", x[indices], perl = TRUE
  )
  if (!any(no_ascii)) return(salida)
  indices <- indices[no_ascii]
  patron <- if (isTRUE(usar_extensiones)) .ftfy_badness_re else .ftfy_badness_re_base
  salida[indices] <- grepl(patron, x[indices], perl = TRUE)
  salida
}
# La misma mascara, leida en las posiciones de una celda: las que cubre algun
# tramo que el detector acusa cuando lee la celda entera, con el contexto que
# la celda le da. Partir una corrida o mirar una pieza suelta no puede acusar
# lo que la celda entera no acusa.
.ftfy_posiciones_acusadas <- function(cps, usar_extensiones = TRUE) {
  n <- length(cps)
  salida <- rep(FALSE, n)
  if (!n || anyNA(cps) || !any(cps >= 128L)) return(salida)
  texto <- tryCatch(intToUtf8(cps), error = function(e) NULL)
  if (is.null(texto) || !validUTF8(texto)) return(rep(TRUE, n))
  patron <- if (isTRUE(usar_extensiones)) .ftfy_badness_re else .ftfy_badness_re_base
  posiciones <- gregexpr(patron, texto, perl = TRUE)[[1L]]
  if (!length(posiciones) || identical(posiciones[[1L]], -1L)) return(salida)
  largos <- attr(posiciones, "match.length")
  for (i in seq_along(posiciones)) {
    fin <- min(n, posiciones[[i]] + largos[[i]] - 1L)
    if (posiciones[[i]] >= 1L && fin >= posiciones[[i]]) {
      salida[posiciones[[i]]:fin] <- TRUE
    }
  }
  salida
}
# La parte legitima de una entrada: las corridas no ASCII que el detector no
# acusa cuando se las mira con el contexto ASCII que las rodea, sin entrar en
# la corrida vecina. La escritura que trae el mojibake mismo no es texto
# legitimo de la celda.
.ftfy_posiciones_legitimas <- function(cps, usar_extensiones = TRUE) {
  n <- length(cps)
  salida <- rep(FALSE, n)
  if (!n || anyNA(cps) || !any(cps >= 128L)) return(salida)
  alto <- cps >= 128L
  corridas <- rle(alto)
  fin <- cumsum(corridas$lengths)
  inicio <- fin - corridas$lengths + 1L
  for (k in which(corridas$values)) {
    desde <- inicio[[k]]
    while (desde > 1L && desde > inicio[[k]] - 2L && !alto[[desde - 1L]]) {
      desde <- desde - 1L
    }
    hasta <- fin[[k]]
    while (hasta < n && hasta < fin[[k]] + 2L && !alto[[hasta + 1L]]) {
      hasta <- hasta + 1L
    }
    if (!.ftfy_es_mojibake(intToUtf8(cps[desde:hasta]), usar_extensiones)) {
      salida[inicio[[k]]:fin[[k]]] <- TRUE
    }
  }
  salida
}
.ftfy_patron_candidatos_rapido <- paste0(
  "(?:[^\\x00-\\x7f][^\\x00-\\x7f]|",
  paste0("[", paste0(intToUtf8(c(0xc2L, 0xc3L), multiple = TRUE), collapse = ""), "] "), "|[",
  paste0(intToUtf8(0x80L:0x9fL, multiple = TRUE), collapse = ""), "])"
)
.ftfy_mascara_candidatos <- function(x, usar_extensiones = TRUE) {
  salida <- rep(FALSE, length(x))
  # Una celda sin marca que no es UTF-8 valido no se puede leer: el perfil la
  # informa como `codificacion_invalida` y ninguna accion la toca. Pasarla por
  # grepl() solo emitiria "input string is invalid UTF-8".
  presentes <- !is.na(x) & (Encoding(x) == "latin1" | validUTF8(x))
  rapidos <- rep(FALSE, length(x))
  reemplazos <- rep(FALSE, length(x))
  if (any(presentes)) {
    rapidos[presentes] <- grepl(
      .ftfy_patron_candidatos_rapido, x[presentes], perl = TRUE
    )
    reemplazos[presentes] <- grepl("\uFFFD", x[presentes], fixed = TRUE)
  }
  indices <- which(rapidos)
  if (length(indices)) {
    salida[indices] <- .ftfy_mascara_mojibake(
      x[indices], usar_extensiones = usar_extensiones
    )
  }
  salida | reemplazos
}
.ftfy_invisibles_ambiguos <- c(0xA0L, 0xADL)
.ftfy_pares_invisibles_ambiguos <- c(
  "C4 A0" = intToUtf8(0x120L),
  "C4 AD" = intToUtf8(0x12DL),
  "C5 A0" = intToUtf8(0x160L),
  "C5 AD" = intToUtf8(0x16DL),
  "C6 A0" = intToUtf8(0x1A0L)
)
.ftfy_claves_pares_invisibles_ambiguos <- paste(
  vapply(strsplit(names(.ftfy_pares_invisibles_ambiguos), " ", fixed = TRUE),
         function(par) strtoi(par[[1L]], 16L), integer(1L)),
  vapply(strsplit(names(.ftfy_pares_invisibles_ambiguos), " ", fixed = TRUE),
         function(par) strtoi(par[[2L]], 16L), integer(1L)),
  sep = ":"
)
.ftfy_pares_signos_caja_ambiguos <- c(
  "C4 8C" = intToUtf8(0x10CL),
  "C4 9C" = intToUtf8(0x11CL),
  "C4 8A" = intToUtf8(0x10AL),
  "C4 9A" = intToUtf8(0x11AL),
  "C4 8E" = intToUtf8(0x10EL),
  "C4 9E" = intToUtf8(0x11EL),
  "C4 9F" = intToUtf8(0x11FL),
  "C5 8C" = intToUtf8(0x14CL),
  "C5 9C" = intToUtf8(0x15CL),
  "C5 8A" = intToUtf8(0x14AL),
  "C5 9A" = intToUtf8(0x15AL),
  "C5 8E" = intToUtf8(0x14EL),
  "C5 9E" = intToUtf8(0x15EL),
  "C5 9F" = intToUtf8(0x15FL)
)
.ftfy_claves_pares_signos_caja_ambiguos <- {
  pares <- do.call(rbind, lapply(
    strsplit(names(.ftfy_pares_signos_caja_ambiguos), " ", fixed = TRUE),
    function(par) strtoi(par, 16L)
  ))
  segundos <- .ftfy_tablas_bytes[["sloppy-windows-1252"]][pares[, 2L] - 0x7fL]
  paste(pares[, 1L], segundos, sep = ":")
}
.ftfy_bytes_desde_codigos <- function(codigos) {
  tabla <- .ftfy_tablas_bytes[["sloppy-windows-1252"]]
  ifelse(codigos < 0x100L, codigos, match(codigos, tabla) + 127L)
}
.ftfy_posiciones_ambiguas <- function(texto) {
  if (length(texto) != 1L || is.na(texto)) return(logical())
  codigos <- tryCatch(utf8ToInt(texto), error = function(e) integer())
  n <- length(codigos)
  salida <- logical(n)
  if (n < 2L) return(salida)
  bytes <- .ftfy_bytes_desde_codigos(codigos)
  claves <- paste(bytes[-n], codigos[-1L], sep = ":")
  invisibles <- claves %in% .ftfy_claves_pares_invisibles_ambiguos
  signos_caja <- claves %in% .ftfy_claves_pares_signos_caja_ambiguos
  posiciones <- which(invisibles | signos_caja)
  if (length(posiciones)) salida[c(posiciones, posiciones + 1L)] <- TRUE
  salida
}
# La misma respuesta para cada elemento de un vector. Todo par ambiguo empieza
# con un caracter no ASCII (el primer byte de cada par es 0xC4 o mas), asi que
# una cadena ASCII no tiene ninguna posicion ambigua: su respuesta es un FALSE
# por caracter, sin recorrerla. Recorrerla de a una costaba casi un segundo en
# una columna de texto de 50.000 filas.
.ftfy_posiciones_ambiguas_vector <- function(textos) {
  salida <- vector("list", length(textos))
  names(salida) <- names(textos)
  if (!length(textos)) return(salida)
  ascii <- !is.na(textos) & !.no_ascii(textos)
  if (any(ascii)) {
    salida[ascii] <- lapply(nchar(textos[ascii], type = "bytes"), logical)
  }
  resto <- which(!ascii)
  if (length(resto)) {
    salida[resto] <- lapply(textos[resto], .ftfy_posiciones_ambiguas)
  }
  salida
}
.ftfy_mascara_proteccion <- function(x, usar_extensiones = TRUE) {
  salida <- .ftfy_mascara_candidatos(x, usar_extensiones = usar_extensiones)
  if (!length(x)) return(salida)
  ambiguas <- vapply(.ftfy_posiciones_ambiguas_vector(x), any, logical(1L),
                     USE.NAMES = FALSE)
  salida | ambiguas
}
.ftfy_umbral_mascara_lcs <- 256L
.ftfy_mascara_lcs <- function(entrada, salida) {
  n <- length(entrada)
  m <- length(salida)
  if (!n) return(logical())
  if (!m) return(rep(TRUE, n))
  if (max(n, m) > .ftfy_umbral_mascara_lcs) return(rep(TRUE, n))

  # La tabla contiene la longitud de la LCS de cada prefijo. El recorrido
  # hacia atras solo marca un punto cuando ambos prefijos terminan en el mismo
  # punto; por construccion, los pares quedan en orden y alcanzan la longitud
  # maxima de una subsecuencia comun.
  tabla <- matrix(0L, nrow = n + 1L, ncol = m + 1L)
  for (i in seq_len(n)) {
    for (j in seq_len(m)) {
      if (identical(entrada[[i]], salida[[j]])) {
        tabla[i + 1L, j + 1L] <- tabla[i, j] + 1L
      } else {
        tabla[i + 1L, j + 1L] <- max(tabla[i, j + 1L], tabla[i + 1L, j])
      }
    }
  }
  alineadas <- rep(FALSE, n)
  x <- n
  y <- m
  while (x > 0L && y > 0L) {
    if (identical(entrada[[x]], salida[[y]])) {
      alineadas[[x]] <- TRUE
      x <- x - 1L
      y <- y - 1L
    } else if (tabla[x, y + 1L] >= tabla[x + 1L, y]) {
      x <- x - 1L
    } else {
      y <- y - 1L
    }
  }
  !alineadas
}
.ftfy_mascara_mojibake_consumida <- function(entrada,
                                             usar_extensiones = TRUE) {
  n <- length(entrada)
  if (!n) return(logical())
  texto <- tryCatch(intToUtf8(entrada), error = function(e) NULL)
  if (is.null(texto) || !validUTF8(texto)) return(rep(FALSE, n))
  patron <- if (isTRUE(usar_extensiones)) .ftfy_badness_re else
    .ftfy_badness_re_base
  posiciones <- gregexpr(patron, texto, perl = TRUE)[[1L]]
  if (!length(posiciones) || identical(posiciones[[1L]], -1L)) {
    return(rep(FALSE, n))
  }
  largos <- attr(posiciones, "match.length")
  encontrados <- regmatches(texto, list(posiciones))[[1L]]
  salida <- rep(FALSE, n)
  # Las posiciones son de puntos de codigo, no de bytes. La alineacion local
  # quita del match los controles que el reparador no consume, por ejemplo un
  # guion blando genuino al final de un tramo largo.
  for (i in seq_along(encontrados)) {
    reparado <- .ftfy_reparar_uno(
      encontrados[[i]], usar_extensiones_inicial = usar_extensiones
    )
    if (length(reparado$texto) != 1L || is.na(reparado$texto) ||
        identical(reparado$texto, encontrados[[i]])) next
    inicio <- posiciones[[i]]
    fin <- min(n, inicio + largos[[i]] - 1L)
    if (inicio < 1L || fin < inicio) next
    entrada <- .codigos_decodificables(encontrados[[i]])
    salida_local <- .codigos_decodificables(reparado$texto)
    if (is.null(entrada) || is.null(salida_local)) next
    local <- if (max(length(entrada), length(salida_local)) >
                 .ftfy_umbral_mascara_lcs) {
      .ftfy_mascara_continuaciones_utf8(entrada)
    } else {
      .ftfy_mascara_lcs(entrada, salida_local)
    }
    if (length(local) == fin - inicio + 1L) {
      salida[inicio:fin] <- salida[inicio:fin] | local
    }
  }
  salida
}
.ftfy_mascara_continuaciones_utf8 <- function(entrada) {
  n <- length(entrada)
  salida <- rep(FALSE, n)
  if (!n) return(salida)
  # Las continuaciones de una secuencia de otra tabla tambien son bytes de una
  # letra rota: en una celda que mezcla latin-1 con Windows-1250, el espacio
  # duro detras de una L con acento agudo es el segundo byte de una S con
  # caron, y quitarlo la dejaba sin reparacion posible. Solo las que pueden ser
  # texto: con el espacio duro o el guion blando como continuacion, todas.
  otras <- .ftfy_secuencias_utf8(entrada)
  if (length(otras$inicio)) {
    largos <- otras$fin - otras$inicio
    con_resto <- largos > 0L
    salida[sequence(largos[con_resto], from = otras$inicio[con_resto] + 1L)] <- TRUE
  }
  inicios <- which(entrada >= 0xC2L & entrada <= 0xF4L)
  if (!length(inicios)) return(salida)
  for (inicio in inicios) {
    longitud <- if (entrada[[inicio]] <= 0xDFL) {
      1L
    } else if (entrada[[inicio]] <= 0xEFL) {
      2L
    } else {
      3L
    }
    for (desplazamiento in seq_len(longitud)) {
      posicion <- inicio + desplazamiento
      if (posicion > n ||
          !entrada[[posicion]] %in% .ftfy_representaciones_continuacion) break
      salida[[posicion]] <- TRUE
    }
  }
  salida
}
.ftfy_mascara_respaldo <- function(entrada, usar_extensiones = TRUE) {
  .ftfy_mascara_mojibake_consumida(entrada, usar_extensiones) |
    .ftfy_mascara_continuaciones_utf8(entrada)
}
# `respaldo = FALSE` es para quien necesita saber que se alineo: un tramo que
# supera la tabla acotada y cambio sale `NA`, sin decidir, en lugar de la
# mascara de respaldo, que protege todo lo que la reparacion podria consumir
# y no dice que consumio.
.ftfy_mascara_no_alineada_tramo <- function(entrada, salida, respaldo = TRUE) {
  n <- length(entrada)
  if (!n) return(logical())
  if (max(n, length(salida)) > .ftfy_umbral_mascara_lcs) {
    if (!isTRUE(respaldo)) {
      return(if (identical(entrada, salida)) rep(FALSE, n) else rep(NA, n))
    }
    # Sin una tabla acotada, las coincidencias del detector separan lo que el
    # motor puede consumir de los controles genuinos que deja como estan.
    return(.ftfy_mascara_respaldo(entrada))
  }
  .ftfy_mascara_lcs(entrada, salida)
}
.ftfy_mascara_no_alineada <- function(entrada, salida, respaldo = TRUE) {
  n <- length(entrada)
  m <- length(salida)
  if (!n) return(logical())
  ascii_entrada <- which(entrada <= 0x7fL)
  ascii_salida <- which(salida <= 0x7fL)
  # La reparacion puede consumir un espacio ASCII en `restore_byte_a0`, o un
  # signo ASCII en una secuencia con perdida, y no crea ASCII nuevo. Si las
  # dos secuencias ASCII coinciden, ninguna se consumio y cada una es un
  # ancla exacta: la alineacion cara corre solo entre dos anclas, y el costo
  # queda lineal en el largo de la celda aunque tenga muchas letras rotas.
  # Sin anclas comunes, una celda corta usa la misma LCS acotada y una larga se
  # protege entera: del lado seguro no se quita ninguna posicion que la
  # reparacion pueda necesitar.
  if (!length(ascii_entrada) || !length(ascii_salida) ||
      length(ascii_entrada) != length(ascii_salida) ||
      !identical(entrada[ascii_entrada], salida[ascii_salida])) {
    return(.ftfy_mascara_no_alineada_tramo(entrada, salida, respaldo))
  }
  protegidas <- rep(FALSE, n)
  inicio_entrada <- 1L
  inicio_salida <- 1L
  for (i in seq_along(ascii_entrada)) {
    fin_entrada <- ascii_entrada[[i]] - 1L
    fin_salida <- ascii_salida[[i]] - 1L
    if (inicio_entrada <= fin_entrada) {
      tramo_salida <- if (inicio_salida <= fin_salida) {
        salida[inicio_salida:fin_salida]
      } else {
        integer()
      }
      protegidas[inicio_entrada:fin_entrada] <-
        .ftfy_mascara_no_alineada_tramo(
          entrada[inicio_entrada:fin_entrada], tramo_salida, respaldo
        )
    }
    inicio_entrada <- ascii_entrada[[i]] + 1L
    inicio_salida <- ascii_salida[[i]] + 1L
  }
  if (inicio_entrada <= n) {
    tramo_salida <- if (inicio_salida <= m) salida[inicio_salida:m] else integer()
    protegidas[inicio_entrada:n] <- .ftfy_mascara_no_alineada_tramo(
      entrada[inicio_entrada:n], tramo_salida, respaldo
    )
  }
  protegidas
}

# La mascara sale de la salida del reparador, no de una copia de sus reglas.
# Marca los puntos de la entrada que no pueden alinearse con la salida y que,
# por tanto, la reparacion consumio o reemplazo. Solo se calcula cuando hay un
# punto del rango que alguna accion de invisibles puede tocar.
.ftfy_posiciones_consumidas <- function(texto, reparado = NULL,
                                        consumidas = NULL,
                                        estado = NULL,
                                        max_iteraciones = 20L) {
  entrada <- .codigos_decodificables(texto)
  if (is.null(entrada)) return(logical())
  # El atajo mira las mismas representaciones que la mascara de respaldo. El
  # perfil y `aplicar()` piden la mascara por aqui: con un conjunto para cada
  # uno, el perfil contaba celdas que la accion despues dejaba como estaban.
  if (!any(entrada %in% .ftfy_representaciones_continuacion) &&
      (is.null(consumidas) || !any(consumidas))) {
    return(rep(FALSE, length(entrada)))
  }
  if (is.null(reparado)) {
    resultado <- .ftfy_reparar_uno(
      texto, max_iteraciones = max_iteraciones
    )
    reparado <- resultado$texto
    estado <- resultado$estado
  }
  if (length(reparado) != 1L || is.na(reparado)) {
    return(rep(FALSE, length(entrada)))
  }
  if (identical(reparado, texto) || identical(estado, "reparado_parcialmente") ||
      .ftfy_es_mojibake(reparado) ||
      grepl("\uFFFD", reparado, fixed = TRUE)) {
    mascara <- .ftfy_mascara_respaldo(entrada)
    if (!is.null(consumidas) && length(consumidas) == length(mascara)) {
      mascara <- mascara | consumidas
    }
    # Un C1 que la reparacion deja como esta (sin equivalente en
    # Windows-1252, suelto) es un control genuino: se cuenta y se quita, como
    # siempre. Quitarlo resuelve el defecto que el hallazgo de codificacion
    # senalaba, asi que ese hallazgo puede no volver en el perfil siguiente.
    return(mascara)
  }
  salida <- .codigos_decodificables(reparado)
  if (is.null(salida)) return(rep(FALSE, length(entrada)))
  mascara <- .ftfy_mascara_no_alineada(entrada, salida)
  if (!is.null(consumidas) && length(consumidas) == length(mascara)) {
    mascara <- mascara | consumidas
  }
  mascara
}
.ftfy_posiciones_consumidas_vector <- function(textos, codificacion = NULL,
                                               max_iteraciones = 20L,
                                               solo = NULL) {
  n <- length(textos)
  salida <- vector("list", n)
  if (!n) return(salida)
  if (is.null(solo)) {
    solo <- rep(TRUE, n)
  } else if (length(solo) != n) {
    solo <- rep(FALSE, n)
  } else {
    solo <- !is.na(solo) & solo
  }
  if (!any(solo)) return(salida)
  usa_subconjunto <- is.null(codificacion)
  if (usa_subconjunto) {
    codificacion <- .analizar_codificacion(
      textos[solo], max_iteraciones = max_iteraciones
    )
    valores <- codificacion$valores
    if (is.null(valores)) valores <- textos[solo]
    candidatos <- codificacion$candidatos
    reparados <- codificacion$reparados
    estados <- codificacion$estados
    consumidas_valores <- codificacion$consumidas
    indices <- match(textos[solo], valores)
    posiciones <- which(solo)
  } else {
    valores <- codificacion$valores
    if (is.null(valores)) valores <- textos
    candidatos <- codificacion$candidatos_valores
    if (is.null(candidatos)) candidatos <- codificacion$candidatos
    reparados <- codificacion$reparados_valores
    if (is.null(reparados)) reparados <- codificacion$reparados
    estados <- codificacion$estados_valores
    if (is.null(estados)) estados <- codificacion$estados
    consumidas_valores <- codificacion$consumidas_valores
    if (is.null(consumidas_valores)) consumidas_valores <- codificacion$consumidas
    indices <- match(textos, valores)
    posiciones <- which(solo)
  }
  if (length(valores) != length(candidatos) ||
      length(valores) != length(reparados)) {
    return(salida)
  }
  cache <- vector("list", length(valores))
  calculadas <- rep(FALSE, length(valores))
  for (i in posiciones) {
    j <- if (usa_subconjunto) indices[[match(i, posiciones)]] else indices[[i]]
    if (is.na(j) || !isTRUE(candidatos[[j]]) ||
        is.na(reparados[[j]])) {
      next
    }
    if (!calculadas[[j]]) {
      cache[[j]] <- .ftfy_posiciones_consumidas(
        valores[[j]], reparado = reparados[[j]],
        consumidas = if (length(consumidas_valores)) consumidas_valores[[j]],
        estado = if (length(estados)) estados[[j]],
        max_iteraciones = max_iteraciones
      )
      calculadas[[j]] <- TRUE
    }
    salida[[i]] <- cache[[j]]
  }
  salida
}
.ftfy_codificar <- function(texto, tabla, permitir_perdida = FALSE) {
  cps <- utf8ToInt(texto)
  if (anyNA(cps)) return(NULL)
  bytes <- integer(length(cps))
  ascii <- cps < 128L
  bytes[ascii] <- cps[ascii]
  if (any(!ascii)) {
    cp_no_ascii <- cps[!ascii]
    perdidos <- cp_no_ascii == 0xfffdL
    idx <- match(cp_no_ascii[!perdidos], tabla)
    if (anyNA(idx)) return(NULL)
    valores <- integer(length(cp_no_ascii))
    valores[perdidos] <- 0x1aL
    valores[!perdidos] <- 127L + idx
    if (!permitir_perdida && any(perdidos)) return(NULL)
    bytes[!ascii] <- valores
  }
  as.raw(bytes)
}
.ftfy_desde_utf8 <- function(bytes) {
  if (is.null(bytes) || !length(bytes)) return(NULL)
  valores <- as.integer(bytes)
  if (any(valores %in% c(0xedL, 0xc0L))) {
    puntos <- .ftfy_desde_utf8_variantes(bytes)
    # R no puede materializar U+0000 dentro de una cadena.  No aceptar una
    # decodificación que lo contenga: intToUtf8() lo omitiría y la reparación
    # perdería un carácter del dato de entrada.
    if (!is.null(puntos) && !any(puntos == 0L)) {
      return(intToUtf8(puntos))
    }
  }
  if (any(bytes == as.raw(0L))) return(NULL)
  texto <- rawToChar(bytes)
  Encoding(texto) <- "UTF-8"
  if (validUTF8(texto)) texto else NULL
}
.ftfy_desde_utf8_variantes <- function(bytes) {
  valores <- as.integer(bytes)
  n <- length(valores)
  if (!n) return(integer())
  continuacion <- function(x) x >= 0x80L && x <= 0xbfL
  puntos <- integer()
  i <- 1L
  while (i <= n) {
    b <- valores[[i]]
    if (b == 0xc0L && i < n && valores[[i + 1L]] == 0x80L) {
      puntos <- c(puntos, 0L)
      i <- i + 2L
      next
    }
    if (b == 0xedL && i + 5L <= n &&
        valores[[i + 1L]] %in% 0xa0L:0xafL &&
        continuacion(valores[[i + 2L]]) &&
        valores[[i + 3L]] == 0xedL &&
        valores[[i + 4L]] %in% 0xb0L:0xbfL &&
        continuacion(valores[[i + 5L]])) {
      alto <- 0xd800L + (valores[[i + 1L]] - 0xa0L) * 0x40L +
        (valores[[i + 2L]] - 0x80L)
      bajo <- 0xdc00L + (valores[[i + 4L]] - 0xb0L) * 0x40L +
        (valores[[i + 5L]] - 0x80L)
      puntos <- c(puntos, 0x10000L + (alto - 0xd800L) * 0x400L +
                    (bajo - 0xdc00L))
      i <- i + 6L
      next
    }
    if (b <= 0x7fL) {
      puntos <- c(puntos, b)
      i <- i + 1L
      next
    }
    if (b %in% 0xc2L:0xdfL && i < n && continuacion(valores[[i + 1L]])) {
      puntos <- c(puntos, (b - 0xc0L) * 0x40L +
                    valores[[i + 1L]] - 0x80L)
      i <- i + 2L
      next
    }
    if (b == 0xe0L && i + 2L <= n && valores[[i + 1L]] %in% 0xa0L:0xbfL &&
        continuacion(valores[[i + 2L]])) {
      puntos <- c(puntos, (b - 0xe0L) * 0x1000L +
                    (valores[[i + 1L]] - 0x80L) * 0x40L +
                    valores[[i + 2L]] - 0x80L)
      i <- i + 3L
      next
    }
    if (b %in% c(0xe1L:0xecL, 0xeeL:0xefL) && i + 2L <= n &&
        continuacion(valores[[i + 1L]]) && continuacion(valores[[i + 2L]])) {
      puntos <- c(puntos, (b - 0xe0L) * 0x1000L +
                    (valores[[i + 1L]] - 0x80L) * 0x40L +
                    valores[[i + 2L]] - 0x80L)
      i <- i + 3L
      next
    }
    if (b == 0xedL && i + 2L <= n && valores[[i + 1L]] %in% 0x80L:0x9fL &&
        continuacion(valores[[i + 2L]])) {
      puntos <- c(puntos, (b - 0xe0L) * 0x1000L +
                    (valores[[i + 1L]] - 0x80L) * 0x40L +
                    valores[[i + 2L]] - 0x80L)
      i <- i + 3L
      next
    }
    if (b == 0xf0L && i + 3L <= n && valores[[i + 1L]] %in% 0x90L:0xbfL &&
        continuacion(valores[[i + 2L]]) && continuacion(valores[[i + 3L]])) {
      puntos <- c(puntos, (b - 0xf0L) * 0x40000L +
                    (valores[[i + 1L]] - 0x80L) * 0x1000L +
                    (valores[[i + 2L]] - 0x80L) * 0x40L +
                    valores[[i + 3L]] - 0x80L)
      i <- i + 4L
      next
    }
    if (b %in% 0xf1L:0xf3L && i + 3L <= n &&
        continuacion(valores[[i + 1L]]) && continuacion(valores[[i + 2L]]) &&
        continuacion(valores[[i + 3L]])) {
      puntos <- c(puntos, (b - 0xf0L) * 0x40000L +
                    (valores[[i + 1L]] - 0x80L) * 0x1000L +
                    (valores[[i + 2L]] - 0x80L) * 0x40L +
                    valores[[i + 3L]] - 0x80L)
      i <- i + 4L
      next
    }
    if (b == 0xf4L && i + 3L <= n && valores[[i + 1L]] %in% 0x80L:0x8fL &&
        continuacion(valores[[i + 2L]]) && continuacion(valores[[i + 3L]])) {
      puntos <- c(puntos, (b - 0xf0L) * 0x40000L +
                    (valores[[i + 1L]] - 0x80L) * 0x1000L +
                    (valores[[i + 2L]] - 0x80L) * 0x40L +
                    valores[[i + 3L]] - 0x80L)
      i <- i + 4L
      next
    }
    return(NULL)
  }
  puntos
}
# ftfy expresa esta restauracion con dos expresiones regulares. Aqui se hace
# byte a byte, que es lo unico que funciona sin suponer la codificacion de
# origen, asi que las dos expresiones no se usan: estuvieron declaradas y
# muertas, con una prueba que las comparaba contra el fixture de ftfy 6.3.1 sin
# tocar el codigo. Lo que comprueba la implementacion son los casos del fixture.
.ftfy_restaurar_a0 <- function(bytes) {
  if (is.null(bytes) || !length(bytes)) return(NULL)
  valores <- as.integer(bytes)
  n <- length(valores)
  # Toda restauracion vuelve espacio duro un espacio comun que tiene, a uno,
  # dos o tres bytes antes, un byte inicial (C3, los de `.ftfy_iniciales_a0`,
  # E0 a E3 o F0). Sin ninguno, los bucles no cambian nada y no se recorren:
  # son la mayor parte del costo de leer una celda con una tabla.
  espacios <- which(valores == 0x20L)
  inicial <- valores >= 0xc2L
  if (!any((espacios > 1L & inicial[pmax(espacios - 1L, 1L)]) |
           (espacios > 2L & inicial[pmax(espacios - 2L, 1L)]) |
           (espacios > 3L & inicial[pmax(espacios - 3L, 1L)]))) {
    return(NULL)
  }
  origen <- seq_len(n)
  consumidas <- logical(n)
  # Este bucle era cuadratico por dos lados a la vez, y sobre un texto roto de
  # 160 KB hacia que `perfilar()` tardara 65 s sobre una tabla de tres filas:
  #
  #   - `salida <- c(salida, ...)` byte por byte: cada agregado copiaba todo lo
  #     acumulado. El 85 % del tiempo medido con `Rprof` estaba en `c`.
  #   - `resto <- valores[(i + 2L):n]` copiaba TODA la cola en cada vuelta que
  #     entrara en la rama, solo para mirar sus primeros caracteres.
  #
  # Se reserva la salida -cada byte produce a lo sumo tres- y se lleva un indice
  # de escritura; y la comparacion mira `valores` en su lugar, con
  # desplazamiento, sin copiar nada.
  salida <- integer(3L * n)
  origen_salida <- integer(3L * n)
  k <- 0L
  cambiado <- FALSE
  # `desde` es la posicion en `valores` donde arranca la comparacion.
  empieza_en <- function(desde, patron) {
    patron <- utf8ToInt(patron)
    largo <- length(patron)
    desde + largo - 1L <= n &&
      identical(valores[desde:(desde + largo - 1L)], patron)
  }
  # A_GRAVE_WORD_RE: recupera la frontera de palabra y conserva el espacio.
  i <- 1L
  while (i <= n) {
    if (i + 1L <= n && valores[[i]] == 0xc3L && valores[[i + 1L]] == 0x20L) {
      resto_desde <- i + 2L
      excluida <- resto_desde <= n && (
        valores[[resto_desde]] == 0x20L ||
          empieza_en(resto_desde, "quele") ||
          empieza_en(resto_desde, "quela") ||
          empieza_en(resto_desde, "quilo") ||
          empieza_en(resto_desde, "s ")
      )
      if (!isTRUE(excluida)) {
        consumidas[origen[i:(i + 1L)]] <- TRUE
        salida[[k + 1L]] <- 0xc3L
        salida[[k + 2L]] <- 0xa0L
        salida[[k + 3L]] <- 0x20L
        origen_salida[[k + 1L]] <- origen[[i]]
        origen_salida[[k + 2L]] <- origen[[i + 1L]]
        origen_salida[[k + 3L]] <- origen[[i + 1L]]
        k <- k + 3L
        cambiado <- TRUE
        i <- i + 2L
        next
      }
    }
    k <- k + 1L
    salida[[k]] <- valores[[i]]
    origen_salida[[k]] <- origen[[i]]
    i <- i + 1L
  }
  salida <- salida[seq_len(k)]
  origen <- origen_salida[seq_len(k)]

  valores <- salida
  n <- length(valores)
  i <- 1L
  while (i <= n) {
    if (i + 1L <= n && valores[[i]] %in% .ftfy_iniciales_a0 &&
        valores[[i + 1L]] == 0x20L) {
      consumidas[origen[[i + 1L]]] <- TRUE
      valores[[i + 1L]] <- 0xa0L
      cambiado <- TRUE; i <- i + 2L; next
    }
    if (i + 2L <= n && valores[[i]] %in% c(0xe2L, 0xe3L) &&
        valores[[i + 1L]] == 0x20L &&
        valores[[i + 2L]] %in% c(0x80L:0x84L, 0x86L:0x9fL, 0xa1L:0xbfL)) {
      consumidas[origen[[i + 1L]]] <- TRUE
      valores[[i + 1L]] <- 0xa0L
      cambiado <- TRUE; i <- i + 3L; next
    }
    if (i + 2L <= n && valores[[i]] %in% 0xe0L:0xe3L &&
        valores[[i + 1L]] %in% c(0x80L:0x84L, 0x86L:0x9fL, 0xa1L:0xbfL) &&
        valores[[i + 2L]] == 0x20L) {
      consumidas[origen[[i + 2L]]] <- TRUE
      valores[[i + 2L]] <- 0xa0L
      cambiado <- TRUE; i <- i + 3L; next
    }
    if (i + 3L <= n && valores[[i]] == 0xf0L &&
        valores[[i + 1L]] == 0x20L &&
        valores[[i + 2L]] %in% 0x80L:0xbfL &&
        valores[[i + 3L]] %in% 0x80L:0xbfL) {
      consumidas[origen[[i + 1L]]] <- TRUE
      valores[[i + 1L]] <- 0xa0L
      cambiado <- TRUE; i <- i + 4L; next
    }
    if (i + 3L <= n && valores[[i]] == 0xf0L &&
        valores[[i + 1L]] %in% 0x80L:0xbfL &&
        valores[[i + 2L]] == 0x20L &&
        valores[[i + 3L]] %in% 0x80L:0xbfL) {
      consumidas[origen[[i + 2L]]] <- TRUE
      valores[[i + 2L]] <- 0xa0L
      cambiado <- TRUE; i <- i + 4L; next
    }
    if (i + 3L <= n && valores[[i]] == 0xf0L &&
        valores[[i + 1L]] %in% 0x80L:0xbfL &&
        valores[[i + 2L]] %in% 0x80L:0xbfL &&
        valores[[i + 3L]] == 0x20L) {
      consumidas[origen[[i + 3L]]] <- TRUE
      valores[[i + 3L]] <- 0xa0L
      cambiado <- TRUE; i <- i + 4L; next
    }
    i <- i + 1L
  }
  if (!cambiado) return(NULL)
  salida <- as.raw(valores)
  attr(salida, "ftfy_consumidas") <- consumidas
  salida
}
.ftfy_fix_c1_controls <- function(texto) {
  cps <- utf8ToInt(texto)
  if (!length(cps) || !any(cps >= 128L & cps <= 159L)) return(texto)
  tabla <- .ftfy_tablas_bytes[["sloppy-windows-1252"]]
  indices <- cps >= 128L & cps <= 159L
  cps[indices] <- tabla[cps[indices] - 127L]
  intToUtf8(cps)
}
.ftfy_decode_inconsistent_utf8 <- function(texto, usar_extensiones = TRUE) {
  # UTF8_DETECTOR_RE encuentra subcadenas de mojibake, no corridas completas
  # de no-ASCII. Cada subcadena se repara recursivamente sólo si es más corta
  # que el valor total, como en ftfy.
  coincidencias <- gregexpr(.ftfy_utf8_detector_re, texto, perl = TRUE)[[1L]]
  longitudes <- attr(coincidencias, "match.length")
  # A_GRAVE_WORD_RE también puede dejar una secuencia ``Ã `` aislada. La
  # expresión histórica de ftfy la encuentra; conservar esta puerta explícita
  # permite reparar esa palabra sin ampliar el detector de otros casos.
  a_grave <- gregexpr("\u00c3 ", texto, fixed = TRUE)[[1L]]
  if (!identical(a_grave, -1L)) {
    longitudes_a_grave <- attr(a_grave, "match.length")
    if (identical(coincidencias, -1L)) {
      coincidencias <- a_grave
      longitudes <- longitudes_a_grave
    } else {
      posiciones <- c(coincidencias, a_grave)
      longitudes <- c(longitudes, longitudes_a_grave)
      orden <- .orden_por_bytes(posiciones)
      coincidencias <- posiciones[orden]
      longitudes <- longitudes[orden]
    }
  }
  if (identical(coincidencias, -1L)) return(texto)
  # La cadena se arma UNA vez, juntando los tramos.
  #
  # Antes se recorria al reves reemplazando dentro de `salida`, y cada reemplazo
  # rehacia la cadena completa con `paste0(substr(...), ..., substr(...))`: con N
  # coincidencias sobre un texto de largo L el costo era O(N x L). Medido:
  # 20 KB -> 0,27 s, 80 KB -> 2,77 s, 160 KB -> 9,94 s -cuadruplicar el largo
  # multiplicaba por 37 el tiempo-, y `perfilar()` sobre una tabla de tres filas
  # con un valor roto de 160 KB tardaba 65 s. Un valor de 1 MB habria sido
  # intratable, y un texto largo y roto es justo lo que aparece en datos sucios.
  #
  # Recorriendo hacia adelante y acumulando tramos, cada caracter se copia una
  # sola vez. El resultado es el mismo: los desplazamientos siempre se leyeron
  # sobre `texto`, no sobre la cadena parcialmente reemplazada.
  largo_total <- nchar(texto)
  piezas <- vector("list", 2L * length(coincidencias) + 1L)
  k <- 0L
  ultimo <- 1L
  # Si la reparacion de alguna subcadena no fue unica, la celda tampoco: lo
  # dice un atributo que el bucle de la reparacion lee y quita.
  otra_lectura <- FALSE
  reparados <- list()
  for (i in seq_along(coincidencias)) {
    desde <- coincidencias[[i]]
    hasta <- desde + longitudes[[i]] - 1L
    # Dos coincidencias pueden solaparse -el detector y la puerta de `Ã ` se
    # mezclan-, y en ese caso la segunda ya quedo dentro del tramo emitido.
    if (desde < ultimo) next
    segmento <- substring(texto, desde, hasta)
    reemplazo <- segmento
    k <- k + 1L; piezas[[k]] <- substring(texto, ultimo, desde - 1L)
    k <- k + 1L
    if (nchar(segmento) < largo_total && .ftfy_es_mojibake(segmento)) {
      reparado <- .ftfy_reparar_juzgado(
        segmento, usar_extensiones_inicial = usar_extensiones
      )
      reemplazo <- reparado$texto
      reparado$segmento <- segmento
      reparado$pieza <- k
      reparados[[length(reparados) + 1L]] <- reparado
    }
    piezas[[k]] <- reemplazo
    ultimo <- hasta + 1L
  }
  k <- k + 1L; piezas[[k]] <- substring(texto, ultimo, largo_total)
  tablas_solas <- character()
  salidas <- character()
  for (reparado in reparados) {
    if (identical(reparado$unica, FALSE)) otra_lectura <- TRUE
    if (isTRUE(reparado$sola)) {
      tablas_solas <- c(tablas_solas, sub("^encode:([^;]+);.*$", "\\1",
                                          grep("^encode:", reparado$pasos,
                                               value = TRUE)))
    }
    salidas <- c(salidas, reparado$texto)
  }
  # Una subcadena que se leyo entera porque su camino acusado no termino
  # (`sola`, `.ftfy_reparar_juzgado()`) no prueba la lectura de las demas. La
  # celda tiene otra lectura si otra subcadena todavia admite una pasada de las
  # tablas que esa necesito -leida con ella da otro texto valido: quedo a mitad
  # de camino-, si otra subcadena consumio un control C1 (que puede ser el
  # dato) o si alguna corrida no ASCII de la salida todavia se lee con alguna
  # tabla.
  if (!otra_lectura && length(tablas_solas)) {
    for (tabla in unique(tablas_solas)) {
      if (any(vapply(salidas, function(s) {
        !is.null(.ftfy_leer_con_tabla(s, tabla))
      }, logical(1L)))) {
        otra_lectura <- TRUE
        break
      }
    }
  }
  if (!otra_lectura && length(tablas_solas)) {
    for (reparado in reparados) {
      if (isTRUE(reparado$sola)) next
      ce <- utf8ToInt(reparado$segmento)
      c1 <- ce[ce >= 0x80L & ce <= 0x9FL]
      if (length(c1) && !all(c1 %in% utf8ToInt(reparado$texto))) {
        otra_lectura <- TRUE
        break
      }
    }
  }
  salida <- paste0(unlist(piezas[seq_len(k)], use.names = FALSE), collapse = "")
  if (!otra_lectura && length(tablas_solas)) {
    corridas <- regmatches(salida, gregexpr("[^\\x01-\\x7f]+", salida,
                                            perl = TRUE))[[1L]]
    for (corrida in corridas) {
      if (any(vapply(names(.ftfy_tablas_bytes), function(tabla) {
        !is.null(.ftfy_leer_con_tabla(corrida, tabla))
      }, logical(1L)))) {
        otra_lectura <- TRUE
        break
      }
    }
  }
  if (otra_lectura) attr(salida, "ftfy_otra_lectura") <- TRUE
  salida
}
.ftfy_replace_lossy_sequences <- function(bytes) {
  # Es la transliteracion en enteros de LOSSY_UTF8_RE de ftfy. El byte 0x1A
  # representa un U+FFFD que un codec estricto ya habia producido.
  valores <- as.integer(bytes)
  # Cada secuencia con perdida lleva un 0x1A o un signo de pregunta (0x3F): sin
  # ninguno, el recorrido devolveria los mismos bytes.
  if (!any(valores == 0x1aL | valores == 0x3fL)) return(bytes)
  n <- length(valores)
  salida <- integer()
  reemplazo <- c(0xefL, 0xbfL, 0xbdL)
  es_continuacion <- function(x) x >= 0x80L && x <= 0xbfL
  es_marca <- function(x) x == 0x1aL || x == 0x3fL
  es_continuacion_o_sustituto <- function(x) x == 0x1aL || es_continuacion(x)
  i <- 1L
  while (i <= n) {
    inicio <- i
    largo <- 0L
    if (valores[[i]] == 0x1aL) {
      largo <- 1L
    } else if (i < n && valores[[i]] %in% 0xc2:0xdf &&
               valores[[i + 1L]] == 0x1aL) {
      largo <- 2L
    } else if (i < n && valores[[i]] %in% 0xc2:0xc3 &&
               valores[[i + 1L]] == 0x3fL) {
      largo <- 2L
    } else if (i + 5L <= n && valores[[i]] == 0xedL &&
               valores[[i + 1L]] %in% 0xa0:0xaf &&
               es_marca(valores[[i + 2L]]) && valores[[i + 3L]] == 0xedL &&
               valores[[i + 4L]] %in% 0xb0:0xbf &&
               es_continuacion_o_sustituto(valores[[i + 5L]])) {
      largo <- 6L
    } else if (i + 5L <= n && valores[[i]] == 0xedL &&
               valores[[i + 1L]] %in% 0xa0:0xaf &&
               es_continuacion_o_sustituto(valores[[i + 2L]]) &&
               valores[[i + 3L]] == 0xedL &&
               valores[[i + 4L]] %in% 0xb0:0xbf &&
               es_marca(valores[[i + 5L]])) {
      largo <- 6L
    } else if (i + 2L <= n && valores[[i]] %in% 0xe0:0xef &&
               es_marca(valores[[i + 1L]]) &&
               es_continuacion_o_sustituto(valores[[i + 2L]])) {
      largo <- 3L
    } else if (i + 2L <= n && valores[[i]] %in% 0xe0:0xef &&
               es_continuacion_o_sustituto(valores[[i + 1L]]) &&
               es_marca(valores[[i + 2L]])) {
      largo <- 3L
    } else if (i + 3L <= n && valores[[i]] %in% 0xf0:0xf4 &&
               es_marca(valores[[i + 1L]]) &&
               es_continuacion_o_sustituto(valores[[i + 2L]]) &&
               es_continuacion_o_sustituto(valores[[i + 3L]])) {
      largo <- 4L
    } else if (i + 3L <= n && valores[[i]] %in% 0xf0:0xf4 &&
               es_continuacion_o_sustituto(valores[[i + 1L]]) &&
               es_marca(valores[[i + 2L]]) &&
               es_continuacion_o_sustituto(valores[[i + 3L]])) {
      largo <- 4L
    } else if (i + 3L <= n && valores[[i]] %in% 0xf0:0xf4 &&
               es_continuacion_o_sustituto(valores[[i + 1L]]) &&
               es_continuacion_o_sustituto(valores[[i + 2L]]) &&
               es_marca(valores[[i + 3L]])) {
      largo <- 4L
    }
    if (largo) {
      salida <- c(salida, reemplazo)
      i <- inicio + largo
    } else {
      salida <- c(salida, valores[[i]])
      i <- i + 1L
    }
  }
  as.raw(salida)
}
# Una pasada con una tabla: la celda codificada con los bytes de la tabla y
# leida como UTF-8. `NULL` si la tabla no escribe algun caracter, si los bytes
# no son UTF-8 o si la lectura no cambia nada.
.ftfy_leer_con_tabla <- function(texto, nombre) {
  es_sloppy <- startsWith(nombre, "sloppy-")
  bytes <- .ftfy_codificar(
    texto, .ftfy_tablas_bytes[[nombre]], permitir_perdida = es_sloppy
  )
  if (is.null(bytes)) return(NULL)
  pasos_transcodificacion <- character()
  if (nombre != "macroman") {
    # Windows-1250 ya tiene una ruta de restauracion especifica para los
    # bytes de este caso conocido; no reinterpretar alli una A con breve y
    # un espacio como la palabra francesa a con acento grave.
    reparados <- if (nombre == "sloppy-windows-1250") NULL else
      .ftfy_restaurar_a0(bytes)
    if (!is.null(reparados)) {
      consumidas <- attr(reparados, "ftfy_consumidas")
      bytes <- reparados
      attr(bytes, "ftfy_consumidas") <- NULL
      pasos_transcodificacion <- c(pasos_transcodificacion, "restore_byte_a0")
    } else {
      consumidas <- NULL
    }
  } else {
    consumidas <- NULL
  }
  if (es_sloppy) {
    reemplazados <- .ftfy_replace_lossy_sequences(bytes)
    if (!identical(reemplazados, bytes)) {
      bytes <- reemplazados
      pasos_transcodificacion <- c(pasos_transcodificacion,
                                   "replace_lossy_sequences")
    }
  }
  salida <- .ftfy_desde_utf8(bytes)
  if (is.null(salida) || identical(salida, texto)) return(NULL)
  decodificador <- if (any(as.integer(bytes) %in% c(0xedL, 0xc0L))) {
    "decode:utf-8-variants"
  } else {
    "decode:utf-8"
  }
  sufijo <- paste(c(paste0("encode:", nombre), pasos_transcodificacion,
                    decodificador), collapse = ";")
  list(texto = salida, paso = sufijo, consumidas = consumidas)
}
# La primera tabla que lee la celda es la del paso, como en ftfy. Si otra de
# las tablas de la reparacion por subcadenas lee la misma celda y da otro
# texto, los mismos bytes tienen dos lecturas, y el orden de las tablas no es
# evidencia de cual vale: la pasada lo dice (`otra_tabla`) y la reparacion no
# sale `reparado` (`.ftfy_reparar_juzgado()`).
.ftfy_un_paso_tablas <- function(texto, tablas = names(.ftfy_tablas_bytes),
                                 otras = TRUE) {
  for (k in seq_along(tablas)) {
    paso <- .ftfy_leer_con_tabla(texto, tablas[[k]])
    if (is.null(paso)) next
    if (isTRUE(otras)) {
      paso$otra_tabla <- .ftfy_otra_tabla_lee(texto, tablas[[k]], paso$texto,
                                              tablas[-seq_len(k)])
    }
    return(paso)
  }
  NULL
}
# Un espacio duro o un guion blando que no continua ninguna secuencia UTF-8 -al
# principio de la celda, despues de un caracter ASCII o de una secuencia ya
# completa- se agrego despues de la mala conversion, como el `&nbsp;` de una
# pagina web. Bastaba uno para que la celda entera no se pudiera decodificar, y
# el motor caia en la reparacion por subcadenas, que solo toca lo que el
# detector reconoce por si solo: un espacio duro delante de
# "\u00c5\u017eanl\u00c4\u00b1urfa" reparaba la segunda letra y dejaba la
# primera, cuando con un espacio comun delante la palabra salia entera. Esos
# caracteres se apartan -un control ASCII que la celda no contiene ocupa su
# lugar-, se decodifica la celda y se los devuelve donde estaban. Solo si
# ninguna tabla decodifica la celda tal como esta (lo que ya se reparaba entero
# sigue el mismo camino), y solo mientras las pasadas anteriores decodificaron
# la celda entera: despues de una reparacion por subcadenas la celda mezcla
# letras ya reparadas, y decodificarla entera volveria a leerlas como bytes
# ("PER\u00da" + espacio duro saldria con una letra arabe). Un control C1
# suelto no se aparta: la bateria de ftfy deja sin reparar la letra rota que lo
# tiene pegado delante ("A" + U+0081 + "\u00c3\u00b1o"), y el motor la sigue.
.ftfy_posiciones_sueltas <- function(cps) {
  # Cada punto se lee como el byte que la mala conversion dejo: el mismo hasta
  # U+00FF (latin-1) y el de Windows-1252 para sus signos, como en
  # `.ftfy_representaciones_continuacion`.
  bytes <- .ftfy_bytes_desde_codigos(cps)
  n <- length(bytes)
  sueltas <- logical(n)
  i <- 1L
  while (i <= n) {
    b <- bytes[[i]]
    if (is.na(b) || b < 0x80L) {
      i <- i + 1L
      next
    }
    largo <- if (b >= 0xc2L && b <= 0xdfL) {
      2L
    } else if (b >= 0xe0L && b <= 0xefL) {
      3L
    } else if (b >= 0xf0L && b <= 0xf4L) {
      4L
    } else {
      0L
    }
    if (largo && i + largo - 1L <= n) {
      siguientes <- bytes[(i + 1L):(i + largo - 1L)]
      if (!anyNA(siguientes) && all(siguientes >= 0x80L & siguientes <= 0xbfL)) {
        i <- i + largo
        next
      }
    }
    if (!largo && cps[[i]] %in% .ftfy_invisibles_ambiguos) sueltas[[i]] <- TRUE
    i <- i + 1L
  }
  sueltas
}
.ftfy_un_paso <- function(texto, apartar_sueltos = TRUE) {
  paso <- .ftfy_un_paso_tablas(texto)
  if (!is.null(paso) || !isTRUE(apartar_sueltos)) return(paso)
  cps <- utf8ToInt(texto)
  if (anyNA(cps) || any(cps == 1L) ||
      !any(cps %in% .ftfy_invisibles_ambiguos)) {
    return(NULL)
  }
  sueltas <- .ftfy_posiciones_sueltas(cps)
  if (!any(sueltas)) return(NULL)
  # Solo las tablas donde cada caracter apartado es su propio byte: es el byte
  # que `.ftfy_posiciones_sueltas()` supuso al decidir que no continua nada. En
  # cp437 o en macroman el mismo caracter es otro byte, y ahi la celda sigue
  # sin poder decodificarse, como en ftfy.
  apartados <- unique(cps[sueltas])
  tablas <- names(.ftfy_tablas_bytes)[vapply(.ftfy_tablas_bytes, function(tabla) {
    all(tabla[apartados - 127L] == apartados)
  }, logical(1L))]
  if (!length(tablas)) return(NULL)
  apartado <- cps
  apartado[sueltas] <- 1L
  paso <- .ftfy_un_paso_tablas(intToUtf8(apartado), tablas = tablas)
  if (is.null(paso)) return(NULL)
  salida <- utf8ToInt(paso$texto)
  lugares <- which(salida == 1L)
  if (length(lugares) != sum(sueltas)) return(NULL)
  salida[lugares] <- cps[sueltas]
  paso$texto <- intToUtf8(salida)
  paso$sueltos <- TRUE
  paso
}
.ftfy_fallback_latin1_windows1252 <- function(texto) {
  cps <- utf8ToInt(texto)
  # ftfy only uses this fallback when the complete value is representable in
  # Latin-1 and is not also representable by its sloppy Windows-1252 map. A
  # value containing, for example, U+20AC must not be rewritten merely because
  # it also contains a C1 control.
  if (!length(cps) || !all(cps <= 255L) ||
      !any(cps >= 128L & cps <= 159L)) return(NULL)
  tabla <- .ftfy_tablas_bytes[["sloppy-windows-1252"]]
  permitidos_windows <- c(0:127, tabla)
  if (all(cps %in% permitidos_windows)) return(NULL)
  indices <- cps >= 128L & cps <= 159L
  cps[indices] <- tabla[cps[indices] - 127L]
  salida <- intToUtf8(cps)
  if (identical(salida, texto)) NULL else salida
}
# Una celda con dos codificaciones: parte de su texto es mojibake y parte es
# texto bien escrito que, leido como bytes, tambien forma UTF-8 valido (una
# letra latina con un espacio duro detras es el par D6 A0, la letra hebrea
# U+05A0). Decodificar la celda entera repara el mojibake y arrastra ese texto.
# Se reconoce por corridas: cada corrida de caracteres no ASCII se mira en su
# contexto, con dos caracteres a cada lado, y la celda arrastra si alguna es
# mojibake y alguna no. Entonces no se decodifica entera: se repara por
# subcadenas, que solo tocan lo que el detector reconoce. Una celda que
# ninguna tabla decodifica entera -casi toda con una corrida bien escrita- ya
# seguia ese camino.
.ftfy_decodificacion_arrastra <- function(texto, usar_extensiones = TRUE,
                                          letras = FALSE) {
  texto <- as.character(texto)
  cps <- utf8ToInt(texto)
  if (anyNA(cps)) return(FALSE)
  no_ascii <- cps >= 128L
  if (!any(no_ascii)) return(FALSE)
  corridas <- rle(no_ascii)
  fin <- cumsum(corridas$lengths)
  inicio <- fin - corridas$lengths + 1L
  cuales <- which(corridas$values)
  if (length(cuales) < 2L) return(FALSE)
  n <- length(cps)
  roto <- vapply(cuales, function(k) {
    desde <- max(1L, inicio[[k]] - 2L)
    # El contexto no entra en la corrida no ASCII vecina: con un solo ASCII en
    # el medio, el segundo byte de una letra de al lado disparaba la exclusion
    # de mayusculas y la corrida bien escrita se daba por rota.
    if (desde < inicio[[k]] - 1L && no_ascii[[desde]]) desde <- desde + 1L
    hasta <- min(n, fin[[k]] + 2L)
    if (hasta > fin[[k]] + 1L && no_ascii[[hasta]]) hasta <- hasta - 1L
    .ftfy_es_mojibake(intToUtf8(cps[desde:hasta]), usar_extensiones)
  }, logical(1L))
  # Solo arrastra una corrida bien escrita que contiene una secuencia UTF-8
  # completa que decodifica a una marca de combinacion (un acento hebreo, un
  # punto vocalico): un texto latino no quiere una marca suelta, y es lo que
  # produce una letra con un espacio duro o un signo detras. Un espacio duro
  # solo, o una letra sin su continuacion, no decodifica a nada. Para el
  # estado, una letra o un caracter de uso privado tambien son una lectura
  # posible: una A con anillo y un NEL son la letra lituana con cedilla, y una
  # o con circunflejo y tres euros, un caracter del plano 16.
  patron <- if (isTRUE(letras)) "^[\\p{L}\\p{M}\\p{Co}]$" else "^\\p{M}$"
  decodifica <- vapply(cuales, function(k) {
    corrida <- cps[inicio[[k]]:fin[[k]]]
    bytes <- .ftfy_bytes_desde_codigos(corrida)
    any(vapply(seq_along(corrida), function(i) {
      b <- bytes[[i]]
      largo <- if (is.na(b)) {
        0L
      } else if (b >= 0xc2L && b <= 0xdfL) {
        2L
      } else if (b >= 0xe0L && b <= 0xefL) {
        3L
      } else if (b >= 0xf0L && b <= 0xf4L) {
        4L
      } else 0L
      if (!largo || i + largo - 1L > length(corrida)) return(FALSE)
      secuencia <- bytes[i:(i + largo - 1L)]
      if (anyNA(secuencia) || !all(secuencia[-1L] >= 0x80L &
                                    secuencia[-1L] <= 0xbfL)) {
        return(FALSE)
      }
      letra <- rawToChar(as.raw(secuencia))
      Encoding(letra) <- "UTF-8"
      validUTF8(letra) && grepl(patron, letra, perl = TRUE)
    }, logical(1L)))
  }, logical(1L))
  any(roto) && any(!roto & decodifica)
}
# Esa guarda cubre las marcas, pero el mismo arrastre cambia letras: una A con
# anillo y un espacio duro son los bytes de una S con caron, y con los mismos
# bytes el texto solo no dice cual de las dos lecturas vale. Ninguna regla las
# separa siempre. Por eso la celda se repara entera, como siempre, y es el
# ESTADO el que dice si esa reparacion toco algo de lo que no hay evidencia
# (`.ftfy_reparar_uno()`): se la compara con la reparacion que decodifica solo
# lo que el detector acusa (`.ftfy_reparar_acusado()`).
#
# Para saber si lo que queda sin acusar podia ser mojibake, la celda se lee por
# unidades: cada secuencia UTF-8 completa que forman sus caracteres leidos con
# los bytes de la tabla del paso -un inicial y sus continuaciones-. El espacio
# comun que `.ftfy_restaurar_a0()` vuelve espacio duro cuenta como
# continuacion, tambien dentro de una secuencia de tres o de cuatro bytes. Un
# caracter inicial nunca es de continuacion, asi que las unidades no se pisan
# y se buscan todas a la vez.
.ftfy_iniciales_a0 <- c(0xc2L, 0xc3L, 0xc5L, 0xceL, 0xd0L, 0xd9L)
.ftfy_unidades_utf8 <- function(cps, tabla = NULL, mapa = NULL) {
  n <- length(cps)
  if (n < 2L) {
    return(list(inicio = integer(), fin = integer(), punto = integer(),
                restaurada = logical()))
  }
  # Los bytes con que la tabla del paso lee cada caracter.
  # `mapa`, si viene, son los caracteres de los bytes 80 a FF de una tabla que
  # la reparacion no usa (`.ftfy_tablas_ajenas`).
  bytes <- if (!is.null(mapa)) {
    ifelse(cps < 0x80L, cps, match(cps, mapa) + 127L)
  } else if (is.null(tabla) ||
               tabla %in% c("latin-1", "sloppy-windows-1252") ||
               is.null(.ftfy_tablas_bytes[[tabla]])) {
    .ftfy_bytes_desde_codigos(cps)
  } else {
    ifelse(cps < 0x80L, cps, match(cps, .ftfy_tablas_bytes[[tabla]]) + 127L)
  }
  bytes[is.na(bytes)] <- 0L
  continua <- bytes >= 0x80L & bytes <= 0xbfL
  mas <- function(valores, d, relleno) {
    c(valores, rep(relleno, 3L))[seq_len(n) + d]
  }
  c1 <- mas(continua, 1L, FALSE)
  c2 <- mas(continua, 2L, FALSE)
  c3 <- mas(continua, 3L, FALSE)
  vuelta <- bytes %in% .ftfy_iniciales_a0 & mas(cps, 1L, 0L) == 0x20L
  largo <- integer(n)
  largo[bytes >= 0xc2L & bytes <= 0xdfL & (c1 | vuelta)] <- 1L
  largo[bytes >= 0xe0L & bytes <= 0xefL & c1 & c2] <- 2L
  largo[bytes >= 0xf0L & bytes <= 0xf4L & c1 & c2 & c3] <- 3L
  # Los espacios comunes que `.ftfy_restaurar_a0()` vuelve espacio duro dentro
  # de una secuencia de tres o de cuatro bytes.
  espacio <- cps == 0x20L
  e1 <- mas(espacio, 1L, FALSE)
  e2 <- mas(espacio, 2L, FALSE)
  e3 <- mas(espacio, 3L, FALSE)
  acepta <- continua & bytes != 0x85L & bytes != 0xa0L
  a1 <- mas(acepta, 1L, FALSE)
  a2 <- mas(acepta, 2L, FALSE)
  libre <- largo == 0L
  tres_a <- libre & bytes %in% c(0xe2L, 0xe3L) & e1 & a2
  tres_b <- libre & bytes >= 0xe0L & bytes <= 0xe3L & a1 & e2
  cuatro_a <- libre & bytes == 0xf0L & e1 & c2 & c3
  cuatro_b <- libre & bytes == 0xf0L & c1 & e2 & c3
  cuatro_c <- libre & bytes == 0xf0L & c1 & c2 & e3
  largo[tres_a | tres_b] <- 2L
  largo[cuatro_a | cuatro_b | cuatro_c] <- 3L
  b1 <- bitwAnd(mas(bytes, 1L, 0L), 0x3fL)
  b1[vuelta | tres_a | cuatro_a] <- 0x20L
  b2 <- bitwAnd(mas(bytes, 2L, 0L), 0x3fL)
  b2[tres_b | cuatro_b] <- 0x20L
  b3 <- bitwAnd(mas(bytes, 3L, 0L), 0x3fL)
  b3[cuatro_c] <- 0x20L
  vuelta <- vuelta | tres_a | tres_b | cuatro_a | cuatro_b | cuatro_c
  punto <- ifelse(
    largo == 1L, bitwAnd(bytes, 0x1fL) * 64L + b1,
    ifelse(largo == 2L, (bitwAnd(bytes, 0x0fL) * 64L + b1) * 64L + b2,
           ((bitwAnd(bytes, 0x07L) * 64L + b1) * 64L + b2) * 64L + b3)
  )
  # Una forma sobrelarga, un sustituto o un punto fuera de Unicode no son
  # UTF-8: la celda entera no se decodifica con ellos.
  cuales <- which(
    largo > 0L & punto >= c(0x80L, 0x800L, 0x10000L)[pmax(largo, 1L)] &
      punto <= 0x10ffffL & !(punto >= 0xd800L & punto <= 0xdfffL)
  )
  list(inicio = cuales, fin = cuales + largo[cuales],
       punto = as.integer(punto[cuales]), restaurada = vuelta[cuales])
}
# Las unidades de las otras tablas. Leer las unidades solo con la tabla del
# paso dejaba afuera, en una celda que mezcla dos codificaciones, el mojibake de
# la otra: `L` con acento agudo y un espacio duro son, en Windows-1250, los
# bytes de una S con caron, y en latin-1 no forman nada. Se leen con cada una de
# las tablas que la reparacion por subcadenas reconoce -las de la expresion del
# detector de UTF-8: todas menos MacRoman, cp437 y KOI8-R, donde los bytes
# iniciales son signos de puntuacion o minusculas corrientes y cualquier texto
# bien escrito formaria unidades-, cada tabla por separado y sin los espacios
# que `.ftfy_restaurar_a0()` vuelve espacio duro.
.ftfy_tablas_subcadenas <- setdiff(names(.ftfy_tablas_bytes),
                                   c("macroman", "cp437", "koi8-r"))
# Los caracteres que cada tabla lee como byte inicial de una secuencia: sin
# ninguno en la celda, esa tabla no forma unidades y no se recorre.
.ftfy_iniciales_por_tabla <- lapply(.ftfy_tablas_bytes,
                                    function(t) t[(0xc2L:0xf4L) - 127L])
# Los caracteres que una tabla de la reparacion por subcadenas escribe con otro
# byte que alguna de las demas: una celda sin ninguno se codifica con los
# mismos bytes en todas las que la pueden escribir, y ninguna la lee distinto.
# La dieresis suelta (U+00A8) es A8 en Windows-1252 y 8D en Windows-1257, y
# por eso la `c` con caron rota en Windows-1257 se lee, en Windows-1252, como
# una `I` con tilde.
# Por par de tablas: `.ftfy_ambiguos_por_par[[a]][[b]]` son los caracteres que
# `a` y `b` escriben con bytes distintos.
.ftfy_ambiguos_por_par <- local({
  tablas <- .ftfy_tablas_bytes[.ftfy_tablas_subcadenas]
  lapply(tablas, function(t) {
    lapply(tablas, function(o) {
      comunes <- intersect(t, o)
      comunes[match(comunes, t) != match(comunes, o)]
    })
  })
})
.ftfy_caracteres_ambiguos <- lapply(.ftfy_ambiguos_por_par, function(pares) {
  unique(unlist(pares, use.names = FALSE))
})
# Para cada caracter que escribe alguna tabla de la reparacion por subcadenas,
# que tablas lo escriben (`escriben`), en cuales es un byte inicial
# (`inician`) y, por tabla, en cuales otras tiene otro byte (`ambiguos`): una
# fila por caracter y una columna por tabla, en el orden de
# `.ftfy_tablas_subcadenas`, y una ultima fila vacia para los caracteres que
# ninguna escribe. Descartar una tabla cuesta mirar la matriz en lugar de
# decodificar.
.ftfy_tablas_por_caracter <- local({
  tablas <- .ftfy_tablas_bytes[.ftfy_tablas_subcadenas]
  universo <- unique(unlist(tablas, use.names = FALSE))
  vacia <- matrix(FALSE, length(universo) + 1L, length(tablas))
  escriben <- vacia
  inician <- vacia
  for (k in seq_along(tablas)) {
    escriben[match(tablas[[k]], universo), k] <- TRUE
    inician[match(tablas[[k]][(0xc2L:0xf4L) - 127L], universo), k] <- TRUE
  }
  ambiguos <- lapply(.ftfy_ambiguos_por_par, function(pares) {
    m <- vacia
    for (k in seq_along(pares)) m[match(pares[[k]], universo), k] <- TRUE
    m
  })
  list(universo = universo, escriben = escriben, inician = inician,
       ambiguos = ambiguos)
})
.ftfy_filas_tablas <- function(puntos) {
  i <- match(puntos, .ftfy_tablas_por_caracter$universo)
  i[is.na(i)] <- length(.ftfy_tablas_por_caracter$universo) + 1L
  i
}
# Las tablas de subcadenas que cumplen, para todos los `puntos`, la condicion
# `que` ("escriben" o "inician").
.ftfy_tablas_para <- function(puntos, que = "escriben") {
  m <- .ftfy_tablas_por_caracter[[que]][.ftfy_filas_tablas(puntos), , drop = FALSE]
  .ftfy_tablas_subcadenas[colSums(!m) == 0L]
}
# El sistema de escritura (Script) de cada punto, con el codigo corto de ISO
# 15924: "Zyyy" la escritura comun, "Zinh" la heredada, "Zzzz" un punto sin
# sistema. Y sus extensiones de escritura (Script_Extensions): los sistemas con
# que Unicode usa un caracter, si no es solo el suyo. Las dos tablas salen de la
# base de datos de Unicode (`R/escrituras-unicode.R`).
.ftfy_escritura_de <- function(puntos) {
  k <- findInterval(puntos, .unicode_escritura_inicio)
  dentro <- k > 0L & puntos <= .unicode_escritura_fin[pmax(k, 1L)]
  salida <- rep("Zzzz", length(puntos))
  salida[dentro] <- .unicode_escrituras[.unicode_escritura_indice[k[dentro]]]
  salida
}
.ftfy_extensiones_de <- function(puntos) {
  salida <- as.list(.ftfy_escritura_de(puntos))
  k <- findInterval(puntos, .unicode_extension_inicio)
  dentro <- k > 0L & puntos <= .unicode_extension_fin[pmax(k, 1L)]
  salida[dentro] <- strsplit(.unicode_extension_codigos[k[dentro]], " ",
                             fixed = TRUE)
  salida
}
# Si otra lectura de un tramo vale tanto como la propia. No cuenta si trae algo
# que no puede ser texto: un no caracter, un control o un punto sin asignar.
# Fuera de eso, cada caracter que trae y la propia no cuenta si es de la
# escritura comun o heredada sin otra extension (los signos de puntuacion, los
# digitos y las marcas que comparten todos los sistemas), o si alguno de sus
# sistemas -el suyo o sus extensiones de escritura- esta en el resto de la
# celda (`contexto`: lo que no es el tramo). El signo de apertura de pregunta
# roto dos veces en Windows-1250 queda, tras la primera pasada, como una A con
# circunflejo y una z con punto, y la lectura verdadera es el signo, que es
# comun. Una vocal acentuada, un espacio duro y una raya entre letras latinas
# no son una letra china rota, y una `a` acentuada, un espacio duro y unos
# puntos suspensivos no son los cuatro puntos mongoles: Unicode los da como
# escritura comun, pero con extension mongola y phags-pa, y la celda no tiene
# letras de esos sistemas.
.ftfy_lectura_verosimil <- function(propia, otra, contexto = integer()) {
  p <- utf8ToInt(propia)
  o <- utf8ToInt(otra)
  if (anyNA(p) || anyNA(o) || identical(p, o)) return(FALSE)
  nuevos <- setdiff(o, p)
  if (!length(nuevos)) return(TRUE)
  if (!all(.ftfy_puede_ser_texto(nuevos)) ||
      any(grepl("^[\\p{Cc}\\p{Cn}]$", intToUtf8(nuevos, multiple = TRUE),
                perl = TRUE))) {
    return(FALSE)
  }
  extensiones <- .ftfy_extensiones_de(nuevos)
  comun <- vapply(extensiones, function(e) all(e %in% c("Zyyy", "Zinh")),
                  logical(1L))
  if (all(comun)) return(TRUE)
  propios <- setdiff(.ftfy_escritura_de(unique(contexto)), c("Zyyy", "Zinh", "Zzzz"))
  if (!length(propios)) return(TRUE)
  anclado <- function(e) all(e %in% c("Zyyy", "Zinh")) || any(e %in% propios)
  # La propia lectura tampoco tiene ancla si trae algo de un sistema que la
  # celda no tiene: frente a ella, otra lectura que lo trae tambien vale tanto.
  # Una marca malayalam rota en ISO-8859-2 entre palabras latinas se lee en
  # Windows-1252 como una marca tibetana; las dos son de otro sistema.
  if (!all(vapply(.ftfy_extensiones_de(setdiff(p, o)), anclado, logical(1L)))) {
    return(TRUE)
  }
  all(vapply(extensiones[!comun], anclado, logical(1L)))
}
# Si otra de las tablas de la reparacion por subcadenas tambien lee la celda, o
# una de sus corridas de caracteres no ASCII, y da otro texto que vale tanto
# como el propio (`.ftfy_lectura_verosimil()`). La celda entera solo la pueden
# leer las tablas que siguen a la del paso (las de antes no pudieron); una
# corrida, cualquiera: en una celda con dos codificaciones el resto de la
# celda impide que otra tabla la lea entera, y la corrida sola tiene las mismas
# dos lecturas ("caf" + A con tilde + copyright, espacio, y la `c` con caron
# rota en Windows-1257). MacRoman, cp437 y KOI8-R no cuentan como otra lectura:
# en ellas cualquier texto forma secuencias.
.ftfy_otra_tabla_lee <- function(texto, tabla, salida, siguientes) {
  if (!tabla %in% .ftfy_tablas_subcadenas) return(FALSE)
  cps <- utf8ToInt(texto)
  if (anyNA(cps)) return(FALSE)
  alto <- cps >= 128L
  ambiguo <- cps[alto] %in% .ftfy_caracteres_ambiguos[[tabla]]
  if (!any(ambiguo)) return(FALSE)
  # Solo puede leer otra cosa una tabla que escribe todos los caracteres de una
  # corrida con alguno que escribe con otro byte que la del paso: lo demas se
  # descarta sin decodificar. Suele quedar una sola tabla que mirar (el euro,
  # que solo Windows-1251 escribe con otro byte, junto a una letra que esa
  # tabla no escribe).
  corridas <- rle(alto)
  fin <- cumsum(corridas$lengths)
  inicio <- fin - corridas$lengths + 1L
  grupo <- rep(seq_along(corridas$lengths), corridas$lengths)[alto]
  filas <- .ftfy_filas_tablas(cps[alto])
  porc <- .ftfy_tablas_por_caracter
  en_ambiguos <- porc$ambiguos[[tabla]][filas[ambiguo], , drop = FALSE]
  candidata <- matrix(FALSE, length(corridas$lengths),
                      length(.ftfy_tablas_subcadenas))
  for (j in which(colSums(en_ambiguos) > 0L)) {
    con_ambiguo <- unique(grupo[ambiguo][en_ambiguos[, j]])
    no_escribe <- grupo[!porc$escriben[filas, j]]
    candidata[con_ambiguo[!con_ambiguo %in% no_escribe], j] <- TRUE
  }
  candidata[, .ftfy_tablas_subcadenas == tabla] <- FALSE
  if (!any(candidata)) return(FALSE)
  lee_otro <- function(trozo, propio, otras, contexto) {
    for (otra in otras) {
      leido <- .ftfy_leer_con_tabla(trozo, otra)
      if (!is.null(leido) &&
          .ftfy_lectura_verosimil(propio, leido$texto, contexto)) {
        return(TRUE)
      }
    }
    FALSE
  }
  # La celda entera: una tabla de las que siguen que escribe todo.
  celda <- .ftfy_tablas_subcadenas %in% siguientes &
    .ftfy_tablas_subcadenas %in% .ftfy_tablas_para(unique(cps[alto])) &
    colSums(candidata) > 0L
  if (any(celda) &&
      lee_otro(texto, salida, .ftfy_tablas_subcadenas[celda], cps)) {
    return(TRUE)
  }
  for (k in which(rowSums(candidata) > 0L)) {
    if (corridas$lengths[[k]] < 2L) next
    trozo <- intToUtf8(cps[inicio[[k]]:fin[[k]]])
    propio <- .ftfy_leer_con_tabla(trozo, tabla)
    if (is.null(propio)) next
    if (lee_otro(trozo, propio$texto, .ftfy_tablas_subcadenas[candidata[k, ]],
                 cps[-(inicio[[k]]:fin[[k]])])) {
      return(TRUE)
    }
  }
  FALSE
}
# Leer con todas las tablas encuentra tambien lo que no es mojibake: cualquier
# letra seguida de un espacio duro, de un guion blando o de un signo forma una
# secuencia en alguna tabla. Pero con los mismos bytes el mojibake de verdad
# lee lo mismo, y lo que lee puede ser una letra de otro alfabeto, una marca de
# combinacion (la tilde del vietnamita escrito descompuesto, un punto vocalico
# hebreo o arabe), un digito arabe o persa o una moneda: en Windows-1251, la
# `M` cirilica y la `GJE` cirilica son el acento agudo que combina, y la `SHCHA`
# cirilica con un espacio duro, el cero arabe. Ninguna prueba sobre la secuencia separa el
# texto bien escrito del roto, y el texto de al lado no prueba nada (puede ser
# el mismo mojibake). Por eso una secuencia deja de contar solo si lo que lee
# no puede ser texto en ninguna version de Unicode: un no caracter (U+FDD0 a
# U+FDEF, o los dos ultimos puntos de un plano). Un codigo que la tabla de
# propiedades de PCRE da por sin asignar puede ser una letra o un emoji de una
# version mas nueva, y un control C1 puede ser el dato: cuentan. Todo lo demas
# cuenta tambien, y la celda se declara.
.ftfy_puede_ser_texto <- function(punto) {
  !is.na(punto) & !(punto >= 0xFDD0L & punto <= 0xFDEFL) &
    bitwAnd(punto, 0xFFFFL) < 0xFFFEL
}
# Las secuencias de todas las tablas que pueden ser texto. Las lecturas se
# miran juntas, en una sola llamada.
.ftfy_solo_texto <- function(secuencias) {
  if (!length(secuencias$inicio)) return(secuencias)
  texto <- .ftfy_puede_ser_texto(secuencias$punto)
  list(inicio = secuencias$inicio[texto], fin = secuencias$fin[texto],
       punto = secuencias$punto[texto])
}
# La ultima celda leida: la misma celda se lee varias veces seguidas (las
# piezas, la evidencia de la pasada, lo que quedo sin decodificar, la mascara
# de invisibles), y el resultado depende solo de sus caracteres.
.ftfy_ultima_lectura <- new.env(parent = emptyenv())
# `restauradas = TRUE` suma las secuencias que cierra un espacio comun que
# `.ftfy_restaurar_a0()` volveria espacio duro. Para la evidencia de lo que
# pudo quedar sin decodificar cuentan: una L con acento agudo (U+0139) y un espacio comun son, en
# Windows-1250, una S con caron rota (la pagina web volvio comun el espacio
# duro), y sin ellas la celda salia `reparado` con la letra sin reparar. Leer
# asi una letra bien escrita seguida de un espacio la declara, que es un costo;
# publicar la otra lectura como reparada no. Para partir piezas y para la
# mascara de invisibles no cuentan: un espacio comun no es un invisible ni une
# dos caracteres no ASCII.
.ftfy_secuencias_utf8 <- function(cps, verosimiles = TRUE, restauradas = FALSE) {
  if (identical(cps, .ftfy_ultima_lectura$cps)) {
    todas <- .ftfy_ultima_lectura$todas
  } else {
    todas <- list(inicio = integer(), fin = integer(), punto = integer(),
                  restaurada = logical())
    if (length(cps) >= 2L && !anyNA(cps) && any(cps >= 128L)) {
      altos <- unique(cps[cps >= 128L])
      # latin-1 y Windows-1252 se leen igual (`.ftfy_bytes_desde_codigos()`).
      for (tabla in setdiff(.ftfy_tablas_subcadenas, "latin-1")) {
        if (!any(altos %in% .ftfy_iniciales_por_tabla[[tabla]])) next
        unidades <- .ftfy_unidades_utf8(cps, tabla)
        todas$inicio <- c(todas$inicio, unidades$inicio)
        todas$fin <- c(todas$fin, unidades$fin)
        todas$punto <- c(todas$punto, unidades$punto)
        todas$restaurada <- c(todas$restaurada, unidades$restaurada)
      }
      .ftfy_ultima_lectura$cps <- cps
      .ftfy_ultima_lectura$todas <- todas
    }
  }
  quedan <- if (isTRUE(restauradas)) {
    rep(TRUE, length(todas$inicio))
  } else {
    !todas$restaurada
  }
  elegidas <- list(inicio = todas$inicio[quedan], fin = todas$fin[quedan],
                   punto = todas$punto[quedan])
  if (isTRUE(verosimiles)) .ftfy_solo_texto(elegidas) else elegidas
}
# Cada posicion, el numero de la unidad que la cubre (0 si ninguna).
.ftfy_cobertura_unidades <- function(n, inicio, fin) {
  cubre <- integer(n)
  if (length(inicio)) {
    fin <- pmin(fin, n)
    largos <- fin - inicio + 1L
    cubre[sequence(largos, from = inicio)] <- rep(seq_along(inicio), largos)
  }
  cubre
}
# Si la tabla del paso decodifico la celda entera tal como esta -sin apartar
# invisibles sueltos, sin reemplazar secuencias con perdida ni volver espacio
# duro un espacio, sin un caracter de reemplazo (que se codifica como un byte
# ASCII) y con UTF-8 estricto-, cada caracter no ASCII es parte de una unidad
# de esa tabla: ninguna corrida tiene dos piezas y no hace falta buscarlas. Es
# el caso comun, y buscarlas costaba un quinto del tiempo de una columna de
# mojibake corriente.
.ftfy_paso_cubre_todo <- function(paso, tabla, cps) {
  cubre <- !is.null(paso) && !isTRUE(paso$sueltos) && !any(cps == 0xfffdL) &&
    tabla %in% .ftfy_tablas_subcadenas &&
    startsWith(paso$paso, "encode:") &&
    !grepl("restore_byte_a0|replace_lossy_sequences|utf-8-variants", paso$paso)
  if (!cubre) return(FALSE)
  # Una corrida de dos unidades contiguas puede tener una que sea texto: la
  # o con circunflejo y tres euros, o una e acentuada, unos puntos y una
  # comilla, que la tabla del paso decodifica enteras. Sin corridas contiguas
  # (el caso comun) cada caracter pertenece a una sola unidad y no hay nada
  # que partir.
  n <- length(cps)
  alto <- cps >= 128L
  if (n < 2L || !any(alto[-1L] & alto[-n])) return(TRUE)
  unidades <- .ftfy_unidades_utf8(cps, tabla)
  cubierto <- .ftfy_cobertura_unidades(n, unidades$inicio, unidades$fin)
  !any(alto[-1L] & alto[-n] & cubierto[-1L] != cubierto[-n])
}
# Las unidades de la tabla del paso que pueden ser otro texto pegado al
# mojibake. Tres condiciones, todas sobre la entrada:
# - el detector no acusa ninguna de sus posiciones en la celda entera;
# - lo que la tabla lee en ella no puede ser texto: una unidad de tres o
#   cuatro bytes que lee un caracter sin sistema de escritura (uso privado, sin
#   asignar). Una letra de cualquier escritura, una marca, un ideograma o un
#   signo pueden ser texto aunque sean los unicos de su escritura en la celda;
# - dejarla como esta mientras la tabla lee las demas da texto que el detector
#   tampoco acusa: es una lectura posible.
# Un caracter del plano 16 detras de una e rota es otro texto posible.
.ftfy_unidades_sin_ancla <- function(cps, unidades, acusadas,
                                     usar_extensiones = TRUE, tabla = NULL) {
  k <- length(unidades$inicio)
  if (!k) return(logical())
  n <- length(cps)
  fin <- pmin(n, unidades$fin)
  acusada <- vapply(seq_len(k), function(j) {
    any(acusadas[unidades$inicio[[j]]:fin[[j]]])
  }, logical(1L))
  puntos <- unidades$punto
  rara <- puntos >= 0x800L & .ftfy_escritura_de(puntos) == "Zzzz"
  if (!is.null(tabla)) rara <- rara & !puntos %in% .ftfy_tablas_bytes[[tabla]]
  # La celda con todas las unidades leidas menos la `j`, y donde quedo `j`
  # (las unidades vienen en el orden en que empiezan en la celda).
  leer_menos <- function(j) {
    salida <- integer()
    rango <- integer()
    desde <- 1L
    for (m in seq_len(k)) {
      a <- unidades$inicio[[m]]
      b <- fin[[m]]
      if (a < desde) next
      if (a > desde) salida <- c(salida, cps[desde:(a - 1L)])
      if (m == j) {
        rango <- length(salida) + seq_len(b - a + 1L)
        salida <- c(salida, cps[a:b])
      } else {
        salida <- c(salida, puntos[[m]])
      }
      desde <- b + 1L
    }
    if (desde <= n) salida <- c(salida, cps[desde:n])
    list(cps = salida, rango = rango)
  }
  aparte <- logical(k)
  for (j in which(!acusada & rara)) {
    otra <- leer_menos(j)
    if (!length(otra$rango)) next
    aparte[[j]] <- !any(.ftfy_posiciones_acusadas(otra$cps,
                                                  usar_extensiones)[otra$rango])
  }
  aparte
}
# Una corrida acusada puede juntar dos textos: el mojibake y, pegado por un
# caracter que no es parte de ninguna unidad -un espacio duro o un guion blando
# agregados despues, un signo, un emoji-, un texto bien escrito que tambien
# forma UTF-8 ("caf" + A tilde + copyright, espacio duro, A con anillo y
# espacio duro). Que haya mojibake al lado no es evidencia sobre el resto: la
# corrida se parte en piezas -tramos seguidos de unidades, con las unidades
# que decodifica la pasada: las de la tabla del paso o, sin paso entero, las de
# la reparacion por subcadenas- y cada pieza se mira sola, con dos caracteres
# de contexto que no entran en otra pieza. Devuelve las posiciones de las
# piezas que el detector no acusa. Una corrida de una sola pieza queda como
# estaba, que es el caso comun.
#
# Con MacRoman, cp437 o KOI8-R como tabla del paso, sus unidades no sirven para
# partir: en esas tablas cualquier texto bien escrito forma unidades, y la
# corrida entera queda cubierta ("caf" + A tilde + copyright, espacio duro, n
# con tilde sale en MacRoman como una marca de combinacion y una letra latina
# extendida). Ahi las piezas son las de las tablas de la reparacion por
# subcadenas, y tambien es pieza lo que ninguna de ellas cubre: es lo que solo
# la tabla del paso leeria como UTF-8.
.ftfy_piezas_no_acusadas <- function(cps, inicios, fines, tabla,
                                     usar_extensiones = TRUE,
                                     secuencias = NULL) {
  n <- length(cps)
  sin_evidencia <- !is.null(tabla) && !tabla %in% .ftfy_tablas_subcadenas
  # Para partir, toda secuencia cuenta: una que no se lee como letra (un
  # signo de apertura roto, un euro) tambien es mojibake que separa piezas.
  unidades <- if (is.null(tabla) || sin_evidencia) {
    if (is.null(secuencias)) .ftfy_secuencias_utf8(cps, verosimiles = FALSE) else secuencias
  } else {
    .ftfy_unidades_utf8(cps, tabla)
  }
  cobertura <- .ftfy_cobertura_unidades(n, unidades$inicio, unidades$fin)
  cubierto <- cobertura > 0L
  # Lo que el detector acusa en la celda entera: una unidad que acusa no se
  # aparta sola (`.ftfy_unidades_sin_ancla()`).
  acusadas_celda <- .ftfy_posiciones_acusadas(cps, usar_extensiones)
  # Sin tabla del paso (o con una que no es de subcadenas) cada corrida
  # cubierta es una pieza. Con la tabla del paso, una corrida cubierta entera
  # por varias unidades se parte solo en la unidad que puede ser otro texto
  # (`.ftfy_unidades_sin_ancla()`); las demas unidades seguidas son una pieza,
  # como el mojibake comun de una palabra cirilica o griega, donde el detector
  # acusa solo algunas letras.
  por_unidad <- !is.null(tabla) && !sin_evidencia
  segmento <- cobertura
  if (por_unidad && length(unidades$inicio) > 1L) {
    aparte <- .ftfy_unidades_sin_ancla(cps, unidades, acusadas_celda,
                                       usar_extensiones, tabla)
    grupo <- seq_along(unidades$inicio)
    for (j in seq_along(grupo)[-1L]) {
      if (!aparte[[j]] && !aparte[[j - 1L]] &&
          unidades$inicio[[j]] == unidades$fin[[j - 1L]] + 1L) {
        grupo[[j]] <- grupo[[j - 1L]]
      }
    }
    segmento[cubierto] <- grupo[cobertura[cubierto]]
  }
  piezas <- list()
  for (k in seq_along(inicios)) {
    a <- inicios[[k]]
    b <- fines[[k]]
    if (!any(cubierto[a:b])) next
    tramos <- if (por_unidad) rle(segmento[a:b]) else rle(cubierto[a:b])
    fin_tramo <- cumsum(tramos$lengths) + a - 1L
    inicio_tramo <- fin_tramo - tramos$lengths + 1L
    cuales <- if (sin_evidencia) {
      seq_along(tramos$values)
    } else {
      which(tramos$values > 0L)
    }
    if (length(cuales) < 2L) next
    for (j in cuales) {
      p <- inicio_tramo[[j]]
      q <- fin_tramo[[j]]
      # El contexto se corta donde empieza otra pieza de la misma corrida.
      otra <- function(i) {
        i >= a && i <= b &&
          (if (sin_evidencia) cubierto[[i]] != cubierto[[p]] else cubierto[[i]])
      }
      izq <- p
      while (izq > max(1L, p - 2L) && !otra(izq - 1L)) izq <- izq - 1L
      der <- q
      while (der < min(n, q + 2L) && !otra(der + 1L)) der <- der + 1L
      piezas[[length(piezas) + 1L]] <- c(p, q, izq, der)
    }
  }
  if (!length(piezas)) return(integer())
  ventanas <- vapply(piezas, function(x) intToUtf8(cps[x[[3L]]:x[[4L]]]),
                     character(1L))
  libres <- !.ftfy_mascara_mojibake(ventanas, usar_extensiones)
  if (!any(libres)) return(integer())
  unlist(lapply(piezas[libres], function(x) x[[1L]]:x[[2L]]), use.names = FALSE)
}
# Las corridas de caracteres no ASCII que el detector no acusa, cada una mirada
# con dos caracteres de contexto a cada lado, en una sola llamada, y las piezas
# no acusadas de las corridas acusadas. Devuelve sus posiciones (`apartar`) y
# si alguna trae una unidad (`con_unidades`): un tramo que la reparacion entera
# decodificaria sin que el detector lo acuse, leido con la tabla del paso o con
# cualquiera de las de la reparacion por subcadenas si su lectura puede ser
# texto (`.ftfy_puede_ser_texto()`). `tabla` es la del paso;
# `NULL` si ninguna tabla decodifica la celda entera. `partir = FALSE` cuando
# se sabe que ninguna corrida tiene dos piezas (`.ftfy_paso_cubre_todo()`).
.ftfy_corridas_no_acusadas <- function(cps, usar_extensiones = TRUE,
                                       tabla = NULL, partir = TRUE) {
  nada <- list(apartar = integer(), con_unidades = FALSE)
  n <- length(cps)
  if (n < 1L || anyNA(cps)) return(nada)
  alto <- cps >= 128L
  if (!any(alto)) return(nada)
  corridas <- rle(alto)
  fin_corrida <- cumsum(corridas$lengths)
  inicio_corrida <- fin_corrida - corridas$lengths + 1L
  cuales <- which(corridas$values)
  # El contexto no entra en otra corrida: con un solo caracter ASCII en el
  # medio, el control C1 del mojibake de al lado acusaba la corrida bien
  # escrita que seguia.
  tramos <- vapply(cuales, function(corrida) {
    desde <- max(1L, inicio_corrida[[corrida]] - 2L)
    if (desde < inicio_corrida[[corrida]] - 1L && alto[[desde]]) desde <- desde + 1L
    hasta <- min(n, fin_corrida[[corrida]] + 2L)
    if (hasta > fin_corrida[[corrida]] + 1L && alto[[hasta]]) hasta <- hasta - 1L
    intToUtf8(cps[desde:hasta])
  }, character(1L))
  acusada <- logical(length(corridas$lengths))
  acusada[cuales] <- .ftfy_mascara_mojibake(tramos, usar_extensiones)
  libre <- alto & !rep(acusada, corridas$lengths)
  # Dos unidades y un caracter entre ellas: una corrida de menos de cuatro
  # caracteres no tiene dos piezas.
  largas <- if (isTRUE(partir)) {
    cuales[acusada[cuales] & corridas$lengths[cuales] >= 4L]
  }
  # Las secuencias de todas las tablas se leen una vez: las piezas las usan
  # todas y la evidencia, solo las que pueden ser texto.
  todas <- NULL
  if (length(largas)) {
    if (is.null(tabla) || !tabla %in% .ftfy_tablas_subcadenas) {
      todas <- .ftfy_secuencias_utf8(cps, verosimiles = FALSE)
    }
    libre[.ftfy_piezas_no_acusadas(cps, inicio_corrida[largas],
                                   fin_corrida[largas], tabla,
                                   usar_extensiones, todas)] <- TRUE
  }
  if (!any(libre)) return(nada)
  # Las unidades de la tabla del paso cuentan todas, como siempre: una letra
  # con un espacio duro que daria una marca tambien se declara. La prueba de
  # si puede ser texto es para las de las otras tablas.
  unidades <- .ftfy_unidades_utf8(cps, tabla)
  if (any(libre[unidades$inicio])) {
    return(list(apartar = which(libre), con_unidades = TRUE))
  }
  otras <- .ftfy_secuencias_utf8(cps, restauradas = TRUE)
  con_unidades <- any(libre & .ftfy_cobertura_unidades(n, otras$inicio, otras$fin) > 0L)
  list(apartar = which(libre), con_unidades = con_unidades)
}
# La reparacion por subcadenas puede dejar sin decodificar una secuencia de lo
# acusado: su expresion no mira despues de ciertos caracteres, y la primera
# letra griega o baltica rota que sigue a un espacio duro quedaba como estaba
# mientras el resto de la corrida se reparaba. Es una unidad de la entrada
# -leida con cualquiera de las tablas de esa reparacion, si lo que lee puede
# ser texto- que llega intacta a la salida dentro de una corrida que si cambio.
#
# Una corrida demasiado larga para alinearla (mas de
# `.ftfy_umbral_mascara_lcs` caracteres sin uno ASCII en el medio) que cambio
# se mira en la salida: si en el tramo de salida queda una unidad, quedo algo
# sin decodificar -o la reparacion armo una nueva, que tambien es una lectura
# que la celda no puede dar por buena-. Antes la mascara de respaldo daba por
# consumida toda la corrida, y la misma cola salia `reparado_parcialmente`
# detras de dos letras rotas y `reparado` detras de ciento treinta.
.ftfy_quedaron_en_lo_acusado <- function(entrada, salida) {
  ce <- utf8ToInt(entrada)
  cs <- utf8ToInt(salida)
  if (anyNA(ce) || anyNA(cs)) return(FALSE)
  unidades <- .ftfy_secuencias_utf8(ce, restauradas = TRUE)
  if (!length(unidades$inicio)) return(FALSE)
  cambiada <- .ftfy_mascara_no_alineada(ce, cs, respaldo = FALSE)
  if (anyNA(cambiada)) {
    en_salida <- .ftfy_secuencias_utf8(cs, restauradas = TRUE)
    if (length(en_salida$inicio)) {
      ascii_e <- which(ce <= 0x7fL)
      ascii_s <- which(cs <= 0x7fL)
      # Con las mismas anclas ASCII, el tramo k de la entrada es el tramo k de
      # la salida; sin ellas, la celda entera es un tramo.
      if (length(ascii_e) && length(ascii_e) == length(ascii_s) &&
          identical(ce[ascii_e], cs[ascii_s])) {
        sin_decidir <- unique(cumsum(ce <= 0x7fL)[is.na(cambiada)])
        if (any(cumsum(cs <= 0x7fL)[en_salida$inicio] %in% sin_decidir)) {
          return(TRUE)
        }
      } else {
        return(TRUE)
      }
    }
    cambiada[is.na(cambiada)] <- TRUE
  }
  # Una unidad que llega intacta a la salida quedo sin decodificar mientras la
  # reparacion decodificaba otra, en la misma corrida o en otra. Una corrida
  # que el detector acusaba al entrar y que la reparacion por subcadenas no
  # pudo decodificar ("x" + A con anillo + guion blando, que solo acusa una
  # extension) ya no se acusa en la salida, porque las pasadas siguientes usan
  # la regla base, y la celda salia `reparado` con la corrida sin tocar.
  any(vapply(seq_along(unidades$inicio), function(k) {
    tramo <- unidades$inicio[[k]]:min(length(ce), unidades$fin[[k]])
    !any(cambiada[tramo])
  }, logical(1L)))
}
# El estado de la reparacion que decodifica solo lo acusado sale de su
# resultado: `reparado` solo si no quedo ninguna unidad sin decodificar que
# pudiera ser mojibake y el detector no acusa nada en la salida.
.ftfy_estado_de_la_salida <- function(texto, hubo_pasos, quedaron_unidades,
                                      usar_extensiones = TRUE) {
  if (!isTRUE(hubo_pasos)) return("no_se_pudo")
  # El marcador de reemplazo conserva la perdida de informacion aunque el
  # detector ya no acuse el resto del texto.
  if (isTRUE(quedaron_unidades) || .ftfy_es_mojibake(texto, usar_extensiones) ||
      grepl("\uFFFD", texto, fixed = TRUE)) {
    return("reparado_parcialmente")
  }
  "reparado"
}
# La reparacion que decodifica solo lo que el detector acusa: en cada pasada
# aparta las corridas no acusadas y decodifica el resto. `aparto` dice si
# aparto algo; si no, es la misma reparacion que `.ftfy_reparar_entera()`.
.ftfy_reparar_acusado <- function(x, max_iteraciones = 20L,
                              usar_extensiones_inicial = TRUE) {
  if (length(x) != 1L) {
    return(list(texto = NA_character_, pasos = character(), estado = "sin_texto",
                consumidas = logical()))
  }
  valor <- as.character(x)
  if (is.na(valor) || !nzchar(valor)) {
    return(list(texto = valor, pasos = character(), estado = "sin_texto",
                consumidas = logical()))
  }
  # Lo que no declara codificacion y es UTF-8 valido se MARCA antes de
  # `enc2utf8()`, que sobre un `unknown` consulta `LC_CTYPE`: bajo `C` escapaba
  # sus bytes como texto ASCII (`<c3><83>`) y el motor contestaba
  # `no_parece_roto` sobre el mismo mojibake que en una sesion UTF-8 reparaba.
  # Es la declaracion de la normalizacion, `.declarar_utf8_valido()`.
  actual <- enc2utf8(.declarar_utf8_valido(valor))
  inicial <- actual
  pasos <- character()
  pasos_celdas <- list()
  consumidas <- logical(length(utf8ToInt(actual)))
  primera_pasada <- TRUE
  usar_extensiones <- isTRUE(usar_extensiones_inicial)
  if (!.ftfy_es_mojibake(actual)) {
    # Se devuelve el ORIGINAL, no el resultado de `enc2utf8()`.
    #
    # Con `LC_CTYPE = C`, `enc2utf8()` sobre una cadena con un byte que no forma
    # UTF-8 valido lo reemplaza por su escape literal: `"caf<0xe9>"` sale como
    # los siete caracteres ASCII `caf<e9>`. La funcion devolvia ESO con
    # `estado = "no_parece_roto"`, es decir: cambiaba el texto y declaraba que no
    # habia cambiado nada. En `es_UY.UTF-8` el byte se conservaba, asi que el
    # resultado dependia de la configuracion regional de la sesion.
    #
    # La invariante que esto fija es la que el estado promete: si no se reparo,
    # no se cambia.
    return(list(texto = valor, pasos = pasos,
                estado = if (length(pasos)) "reparado" else "no_parece_roto",
                consumidas = consumidas))
  }
  tope <- max(1L, as.integer(max_iteraciones[[1L]]))
  # Mientras todo lo hecho fue decodificar la celda entera, se pueden apartar
  # los invisibles sueltos (`.ftfy_un_paso()`); despues de cualquier otro paso,
  # no.
  entera <- TRUE
  # Lo que se aparta queda fuera de todos los pasos que siguen: un control
  # ASCII que la celda no trae ocupa su lugar -ningun paso toca ni produce un
  # caracter ASCII- y al final vuelve lo que habia. Una celda que trae todos los
  # controles que pueden hacer de marcador no se decodifica entera: se repara
  # por subcadenas, que solo tocan lo acusado.
  guardados <- integer()
  quedaron_unidades <- FALSE
  aparto <- FALSE
  marcador <- setdiff(c(2:8, 14:31), utf8ToInt(actual))
  apartable <- length(marcador) > 0L
  marcador <- if (apartable) marcador[[1L]] else NA_integer_
  # El primer paso sobre la celda tal como llego es el mismo que da la
  # reparacion entera; se devuelve para que no lo calcule otra vez.
  primer_paso <- NULL
  otra_lectura <- FALSE
  for (i in seq_len(min(tope, 20L))) {
    if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
    paso <- if (apartable) .ftfy_un_paso(actual, apartar_sueltos = entera)
    if (i == 1L && apartable) primer_paso <- list(texto = actual, paso = paso)
    if (isTRUE(entera) && !apartable) {
      juicio <- .ftfy_corridas_no_acusadas(utf8ToInt(actual), usar_extensiones)
      if (isTRUE(juicio$con_unidades)) quedaron_unidades <- TRUE
      aparto <- TRUE
    }
    # En cada pasada se aparta lo que el detector no acusa. Se repite si al
    # apartar cambia la tabla que decodifica la celda, para leer las unidades
    # con sus bytes.
    if (isTRUE(entera) && apartable) {
      tablas_vistas <- character()
      repeat {
        tabla <- if (is.null(paso) || !startsWith(paso$paso, "encode:")) {
          "latin-1"
        } else sub("^encode:([^;]+);.*$", "\\1", paso$paso)
        if (tabla %in% tablas_vistas) break
        tablas_vistas <- c(tablas_vistas, tabla)
        cps <- utf8ToInt(actual)
        juicio <- .ftfy_corridas_no_acusadas(
          cps, usar_extensiones, if (!is.null(paso)) tabla,
          partir = !.ftfy_paso_cubre_todo(paso, tabla, cps)
        )
        if (isTRUE(juicio$con_unidades)) quedaron_unidades <- TRUE
        fuera <- juicio$apartar
        if (!length(fuera)) break
        aparto <- TRUE
        # Lo guardado va en el orden de los marcadores de la celda.
        originales <- rep(NA_integer_, length(cps))
        originales[cps == marcador] <- guardados
        originales[fuera] <- cps[fuera]
        cps[fuera] <- marcador
        guardados <- originales[cps == marcador]
        actual <- intToUtf8(cps)
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        paso <- .ftfy_un_paso(actual, apartar_sueltos = entera)
      }
      if (length(guardados) && !.ftfy_es_mojibake(actual, usar_extensiones)) break
    }
    if (is.null(paso)) {
      entera <- FALSE
      inconsistente <- .ftfy_decode_inconsistent_utf8(actual, usar_extensiones)
      if (isTRUE(attr(inconsistente, "ftfy_otra_lectura"))) otra_lectura <- TRUE
      attr(inconsistente, "ftfy_otra_lectura") <- NULL
      if (!identical(inconsistente, actual)) {
        pasos_celdas[[length(pasos_celdas) + 1L]] <-
          list(antes = actual, despues = inconsistente,
               paso = "decode_inconsistent_utf8")
        actual <- inconsistente
        pasos <- c(pasos, "decode_inconsistent_utf8")
        # Las extensiones de lupa son puertas de entrada. Una vez que se
        # reparo una subcadena, las vueltas siguientes usan la regla base de
        # ftfy y no reinterpretan el residuo producido por fix_c1_controls.
        usar_extensiones <- FALSE
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        next
      }
      fallback <- .ftfy_fallback_latin1_windows1252(actual)
      if (!is.null(fallback)) {
        pasos_celdas[[length(pasos_celdas) + 1L]] <-
          list(antes = actual, despues = fallback,
               paso = "encode:latin-1;decode:windows-1252")
        actual <- fallback
        pasos <- c(pasos, "encode:latin-1;decode:windows-1252")
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        next
      }
      con_c1 <- .ftfy_fix_c1_controls(actual)
      if (!identical(con_c1, actual)) {
        pasos_celdas[[length(pasos_celdas) + 1L]] <-
          list(antes = actual, despues = con_c1, paso = "fix_c1_controls")
        actual <- con_c1
        pasos <- c(pasos, "fix_c1_controls")
        usar_extensiones <- FALSE
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        next
      }
      break
    }
    if (identical(paso$texto, actual)) break
    if (isTRUE(primera_pasada) && !is.null(paso$consumidas) &&
        length(paso$consumidas) == length(consumidas)) {
      consumidas <- consumidas | paso$consumidas
    }
    primera_pasada <- FALSE
    if (isTRUE(paso$otra_tabla)) otra_lectura <- TRUE
    pasos_celdas[[length(pasos_celdas) + 1L]] <-
      list(antes = actual, despues = paso$texto, paso = paso$paso)
    actual <- paso$texto
    pasos <- c(pasos, paso$paso)
    if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
  }
  if (length(guardados)) {
    cps <- utf8ToInt(actual)
    lugares <- which(cps == marcador)
    if (length(lugares) != length(guardados)) {
      # Ningun paso quita ni agrega ese control; si pasara, no se toca la celda.
      return(list(texto = valor, pasos = character(), estado = "no_se_pudo",
                  consumidas = logical(length(consumidas)), aparto = TRUE,
                  pasos_celdas = pasos_celdas))
    }
    cps[lugares] <- guardados
    actual <- intToUtf8(cps)
  }
  if (!quedaron_unidades && "decode_inconsistent_utf8" %in% pasos) {
    quedaron_unidades <- .ftfy_quedaron_en_lo_acusado(inicial, actual)
  }
  estado <- .ftfy_estado_de_la_salida(actual, length(pasos) > 0L, quedaron_unidades,
                                      usar_extensiones)
  # La misma invariante en la salida larga: si no hubo ningun paso, el texto que
  # se devuelve es el que entro, sin la normalizacion de `enc2utf8()` que en un
  # locale C corrompe los bytes invalidos.
  if (!length(pasos)) actual <- valor
  list(texto = actual, pasos = pasos, estado = estado, consumidas = consumidas,
       aparto = aparto, primer_paso = primer_paso, otra_lectura = otra_lectura,
       pasos_celdas = pasos_celdas)
}
# La reparacion de siempre: la celda entera.
.ftfy_reparar_entera <- function(x, max_iteraciones = 20L,
                              usar_extensiones_inicial = TRUE,
                              primer_paso = NULL) {
  if (length(x) != 1L) {
    return(list(texto = NA_character_, pasos = character(), estado = "sin_texto",
                consumidas = logical()))
  }
  valor <- as.character(x)
  if (is.na(valor) || !nzchar(valor)) {
    return(list(texto = valor, pasos = character(), estado = "sin_texto",
                consumidas = logical()))
  }
  # Lo que no declara codificacion y es UTF-8 valido se MARCA antes de
  # `enc2utf8()`, que sobre un `unknown` consulta `LC_CTYPE`: bajo `C` escapaba
  # sus bytes como texto ASCII (`<c3><83>`) y el motor contestaba
  # `no_parece_roto` sobre el mismo mojibake que en una sesion UTF-8 reparaba.
  # Es la declaracion de la normalizacion, `.declarar_utf8_valido()`.
  actual <- enc2utf8(.declarar_utf8_valido(valor))
  pasos <- character()
  pasos_celdas <- list()
  consumidas <- logical(length(utf8ToInt(actual)))
  primera_pasada <- TRUE
  usar_extensiones <- isTRUE(usar_extensiones_inicial)
  if (!.ftfy_es_mojibake(actual)) {
    # Se devuelve el ORIGINAL, no el resultado de `enc2utf8()`.
    #
    # Con `LC_CTYPE = C`, `enc2utf8()` sobre una cadena con un byte que no forma
    # UTF-8 valido lo reemplaza por su escape literal: `"caf<0xe9>"` sale como
    # los siete caracteres ASCII `caf<e9>`. La funcion devolvia ESO con
    # `estado = "no_parece_roto"`, es decir: cambiaba el texto y declaraba que no
    # habia cambiado nada. En `es_UY.UTF-8` el byte se conservaba, asi que el
    # resultado dependia de la configuracion regional de la sesion.
    #
    # La invariante que esto fija es la que el estado promete: si no se reparo,
    # no se cambia.
    return(list(texto = valor, pasos = pasos,
                estado = if (length(pasos)) "reparado" else "no_parece_roto",
                consumidas = consumidas))
  }
  tope <- max(1L, as.integer(max_iteraciones[[1L]]))
  # Mientras todo lo hecho fue decodificar la celda entera, se pueden apartar
  # los invisibles sueltos (`.ftfy_un_paso()`); despues de cualquier otro paso,
  # no.
  entera <- TRUE
  otra_lectura <- FALSE
  for (i in seq_len(min(tope, 20L))) {
    if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
    paso <- if (i == 1L && !is.null(primer_paso) &&
                identical(primer_paso$texto, actual)) {
      primer_paso$paso
    } else {
      .ftfy_un_paso(actual, apartar_sueltos = entera)
    }
    if (!is.null(paso) && isTRUE(entera) &&
        .ftfy_decodificacion_arrastra(actual, usar_extensiones)) {
      paso <- NULL
    }
    if (is.null(paso)) {
      entera <- FALSE
      inconsistente <- .ftfy_decode_inconsistent_utf8(actual, usar_extensiones)
      if (isTRUE(attr(inconsistente, "ftfy_otra_lectura"))) otra_lectura <- TRUE
      attr(inconsistente, "ftfy_otra_lectura") <- NULL
      if (!identical(inconsistente, actual)) {
        pasos_celdas[[length(pasos_celdas) + 1L]] <-
          list(antes = actual, despues = inconsistente,
               paso = "decode_inconsistent_utf8")
        actual <- inconsistente
        pasos <- c(pasos, "decode_inconsistent_utf8")
        # Las extensiones de lupa son puertas de entrada. Una vez que se
        # reparo una subcadena, las vueltas siguientes usan la regla base de
        # ftfy y no reinterpretan el residuo producido por fix_c1_controls.
        usar_extensiones <- FALSE
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        next
      }
      fallback <- .ftfy_fallback_latin1_windows1252(actual)
      if (!is.null(fallback)) {
        pasos_celdas[[length(pasos_celdas) + 1L]] <-
          list(antes = actual, despues = fallback,
               paso = "encode:latin-1;decode:windows-1252")
        actual <- fallback
        pasos <- c(pasos, "encode:latin-1;decode:windows-1252")
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        next
      }
      con_c1 <- .ftfy_fix_c1_controls(actual)
      if (!identical(con_c1, actual)) {
        pasos_celdas[[length(pasos_celdas) + 1L]] <-
          list(antes = actual, despues = con_c1, paso = "fix_c1_controls")
        actual <- con_c1
        pasos <- c(pasos, "fix_c1_controls")
        usar_extensiones <- FALSE
        if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
        next
      }
      break
    }
    if (identical(paso$texto, actual)) break
    if (isTRUE(primera_pasada) && !is.null(paso$consumidas) &&
        length(paso$consumidas) == length(consumidas)) {
      consumidas <- consumidas | paso$consumidas
    }
    primera_pasada <- FALSE
    if (isTRUE(paso$otra_tabla)) otra_lectura <- TRUE
    pasos_celdas[[length(pasos_celdas) + 1L]] <-
      list(antes = actual, despues = paso$texto, paso = paso$paso)
    actual <- paso$texto
    pasos <- c(pasos, paso$paso)
    if (!.ftfy_es_mojibake(actual, usar_extensiones)) break
  }
  estado <- if (!length(pasos)) {
    "no_se_pudo"
  } else if (.ftfy_es_mojibake(actual, usar_extensiones) ||
             grepl("\uFFFD", actual, fixed = TRUE)) {
    # El marcador de reemplazo conserva la p\u00e9rdida de informaci\u00f3n aunque la
    # medida ya no clasifique el resto del texto como mojibake.
    "reparado_parcialmente"
  } else {
    "reparado"
  }
  # La misma invariante en la salida larga: si no hubo ningun paso, el texto que
  # se devuelve es el que entro, sin la normalizacion de `enc2utf8()` que en un
  # locale C corrompe los bytes invalidos.
  if (!length(pasos)) actual <- valor
  list(texto = actual, pasos = pasos, estado = estado, consumidas = consumidas,
       otra_lectura = otra_lectura, pasos_celdas = pasos_celdas)
}
# Los caracteres que, en alguna tabla de la reparacion por subcadenas, son un
# byte inicial que `.ftfy_restaurar_a0()` completa con el espacio de al lado
# (`.ftfy_iniciales_a0`, y E2, E3 y F0 en secuencias de tres y cuatro bytes): un
# caracter no ASCII solo, seguido de un espacio, solo es parte de una secuencia
# si es uno de estos. La `e` acentuada seguida de un espacio no lo es.
.ftfy_iniciales_con_espacio <- unique(unlist(lapply(
  .ftfy_tablas_bytes[.ftfy_tablas_subcadenas],
  function(t) t[c(.ftfy_iniciales_a0, 0xe2L, 0xe3L, 0xf0L) - 127L]
), use.names = FALSE))
# Una pasada mas: la salida entera todavia se lee con una de las tablas de la
# reparacion por subcadenas, y alguna de sus corridas da una lectura que vale
# tanto como la que quedo (`.ftfy_lectura_verosimil()`). El motor se detuvo
# porque el detector ya no acusa nada, no porque no quede lectura: la OE rota
# dos veces queda, tras la primera pasada, como una A con anillo y una comilla
# de cierre delante de "uvre", que el detector no acusa y que Windows-1252 lee
# como la OE, una letra latina como las de al lado. Para leerse entera, cada
# caracter no ASCII tiene que ser parte de una secuencia de dos o mas, salvo un
# byte inicial seguido de un espacio que `.ftfy_restaurar_a0()` volveria
# espacio duro: si alguno queda solo, ninguna tabla la lee y no hace falta
# probarlas.
.ftfy_otra_pasada <- function(texto) {
  cps <- utf8ToInt(texto)
  if (anyNA(cps)) return(FALSE)
  alto <- cps >= 128L
  if (!any(alto)) return(FALSE)
  n <- length(cps)
  solo <- alto & !c(FALSE, alto[-n]) & !c(alto[-1L], FALSE)
  if (any(solo & !(c(cps[-1L], 0L) == 0x20L &
                     cps %in% .ftfy_iniciales_con_espacio))) {
    return(FALSE)
  }
  corridas <- rle(alto)
  fin <- cumsum(corridas$lengths)
  inicio <- fin - corridas$lengths + 1L
  solas <- fin[corridas$values & corridas$lengths == 1L]
  if (length(solas) &&
      (any(solas == length(cps) | cps[pmin(solas + 1L, length(cps))] != 0x20L) ||
       !all(cps[solas] %in% .ftfy_iniciales_con_espacio))) {
    return(FALSE)
  }
  # Y cada corrida tiene que empezar por un byte inicial de la tabla.
  tablas <- intersect(.ftfy_tablas_para(unique(cps[alto])),
                      .ftfy_tablas_para(unique(cps[inicio[corridas$values]]),
                                        "inician"))
  if (!length(tablas)) return(FALSE)
  # Todas las tablas que leen la salida entera, no solo la primera: el signo
  # de apertura de comillas roto dos veces en ISO-8859-2 lo lee primero
  # Windows-1250, como un control, y la lectura verdadera es la de ISO-8859-2.
  for (tabla in tablas) {
    if (is.null(.ftfy_leer_con_tabla(texto, tabla))) next
    for (k in which(corridas$values)) {
      trozo <- intToUtf8(cps[inicio[[k]]:fin[[k]]])
      leido <- .ftfy_leer_con_tabla(trozo, tabla)
      if (!is.null(leido) &&
          .ftfy_lectura_verosimil(trozo, leido$texto, cps[-(inicio[[k]]:fin[[k]])])) {
        return(TRUE)
      }
    }
  }
  FALSE
}
# Los controles C1 que no son parte de ninguna secuencia UTF-8, leida con los
# bytes de latin-1 o con los de cualquiera de las tablas de la reparacion por
# subcadenas: un byte suelto, no la continuacion de una letra rota (la `rho`
# griega rota en Windows-1253 deja un U+0081 detras de una `O` griega).
.ftfy_c1_sueltos <- function(cps) {
  c1 <- cps >= 128L & cps <= 159L
  if (!any(c1)) return(integer())
  n <- length(cps)
  propias <- .ftfy_unidades_utf8(cps)
  c1 <- c1 & .ftfy_cobertura_unidades(n, propias$inicio, propias$fin) == 0L
  if (!any(c1)) return(integer())
  otras <- .ftfy_secuencias_utf8(cps, verosimiles = FALSE, restauradas = TRUE)
  which(c1 & .ftfy_cobertura_unidades(n, otras$inicio, otras$fin) == 0L)
}
# Un C1 que ninguna lectura convierte en otra cosa: o esta suelto, o es el
# resultado de una secuencia valida que decodifica al mismo control (los dos
# caracteres de la codificacion UTF-8 de un C1). En los dos casos la celda trae
# un C1 como dato, aunque la secuencia que lo contiene sea valida. Una secuencia
# pegada a otra no cuenta: en una celda con doble codificacion, el C1 es la
# segunda capa de una letra y la reparacion legitima lo consume. La otra
# secuencia se busca tambien con la tabla del paso: en ISO-8859-2 la A con
# breve y unas comillas bajas son la primera capa de una a con colita. Sin
# una tabla del paso (la reparacion por subcadenas elige una por tramo), con
# las de todas las tablas de esa reparacion.
.ftfy_c1_como_dato <- function(cps, salida = NULL, tabla = NULL) {
  sueltos <- .ftfy_c1_sueltos(cps)
  if (!is.null(salida)) {
    en_salida <- utf8ToInt(salida)
    sueltos <- sueltos[cps[sueltos] %in% en_salida]
  }
  propias <- .ftfy_unidades_utf8(cps)
  conservados <- logical(length(cps))
  if (length(propias$inicio)) {
    c1 <- propias$punto >= 0x80L & propias$punto <= 0x9fL
    if (any(c1)) {
      cubierto <- .ftfy_cobertura_unidades(length(cps), propias$inicio,
                                           propias$fin) > 0L
      del_paso <- if (is.null(tabla)) {
        .ftfy_secuencias_utf8(cps, verosimiles = FALSE)
      } else if (tabla %in% .ftfy_tablas_subcadenas) {
        .ftfy_unidades_utf8(cps, tabla)
      }
      if (!is.null(del_paso)) {
        cubierto <- cubierto |
          .ftfy_cobertura_unidades(length(cps), del_paso$inicio,
                                   del_paso$fin) > 0L
      }
      alto <- cps >= 128L
      aisladas <- (propias$inicio == 1L | !cubierto[pmax(1L, propias$inicio - 1L)]) &
        (propias$fin == length(cps) | !cubierto[pmin(length(cps), propias$fin + 1L)]) &
        ((propias$inicio == 1L | !alto[pmax(1L, propias$inicio - 1L)]) |
           (propias$fin == length(cps) | !alto[pmin(length(cps), propias$fin + 1L)]))
      c1 <- c1 & aisladas
      if (any(c1)) {
        cubre <- .ftfy_cobertura_unidades(length(cps), propias$inicio[c1],
                                          propias$fin[c1])
        conservados <- cubre > 0L
      }
    }
  }
  which(((cps >= 128L & cps <= 159L) & conservados) |
          seq_along(cps) %in% sueltos)
}
# Un tramo que termina en un C1 que continua una secuencia lo decide la regla
# del C1, salvo que traiga un espacio duro que pueda ser dato: en la misma
# unidad que el C1 (la vocal, el espacio duro y el control que se leen como un
# caracter mongol), o en otra unidad que arma una letra de otra escritura que
# el resto del tramo (el signo de multiplicar y el espacio duro, leidos como una
# letra hebrea, pegados a una palabra latina rota dos veces). Entonces el tramo
# necesita evidencia propia. Una palabra hebrea rota dos veces trae el espacio
# duro en una de sus letras, y todo el tramo arma la misma escritura.
.ftfy_c1_decide_tramo <- function(tramo, ultimo, cps, unidades) {
  if (!any(cps[tramo] == 0xA0L)) return(TRUE)
  if (!length(unidades$inicio)) return(FALSE)
  dentro <- which(unidades$inicio >= min(tramo) & unidades$fin <= max(tramo))
  k <- dentro[unidades$inicio[dentro] <= ultimo &
                unidades$fin[dentro] >= ultimo]
  if (length(k) != 1L) return(FALSE)
  if (any(cps[unidades$inicio[[k]]:unidades$fin[[k]]] == 0xA0L)) return(FALSE)
  escrituras <- setdiff(.ftfy_escritura_de(unidades$punto[dentro]),
                        c("Zyyy", "Zinh", "Zzzz"))
  length(unique(escrituras)) <= 1L
}
# Una pasada que no es la primera solo sostiene `reparado` si el tramo que
# consume, tal como lo dejo la pasada anterior, es mojibake que el detector
# acusa. Si consume letras que la pasada anterior dejo bien formadas y no
# acusadas -una vocal acentuada, un espacio duro y una ligadura OE o un control
# C1, que leidos como bytes arman un ideograma o los puntos mongoles-, la
# lectura de una pasada menos tambien es texto y la celda no es unica. El
# tramo se mira por unidades de la tabla de la pasada: una secuencia valida que
# el detector acusa, como la A con anillo y el NEL que se leen como la letra
# lituana, es mojibake; una vocal, un espacio duro y una ligadura juntos no lo
# son aunque formen tres bytes validos. Una letra de otro alfabeto no necesita
# ancla en el resto de la salida, y una repeticion del mismo caracter armado no
# se ancla a si misma.
.ftfy_paso_sin_acusar <- function(antes, despues, tabla = NULL,
                                  usar_extensiones = TRUE,
                                  cps_celda = NULL) {
  ce <- .codigos_decodificables(antes)
  cs <- .codigos_decodificables(despues)
  if (is.null(ce) || is.null(cs) || identical(ce, cs)) return(FALSE)
  # Si todo lo que la pasada arma lo escribe alguna de las tablas de la
  # reparacion por subcadenas, es la capa siguiente de una doble codificacion
  # (la tilde suelta, una comilla, una letra): la pasada lee lo que la
  # anterior dejo, aunque el detector no lo acuse. Tambien una marca de
  # combinacion (un signo arabe o hebreo), salvo que la pasada consuma un
  # espacio duro o un guion blando: una vocal, un espacio duro y una ligadura
  # se leen como un ideograma o un selector mongol que ninguna tabla escribe.
  armados <- setdiff(cs, ce)
  consumidas <- .ftfy_mascara_no_alineada(ce, cs)
  pegado <- any(consumidas & ce %in% .ftfy_invisibles_ambiguos, na.rm = TRUE)
  marcas <- !pegado & grepl("^\\p{M}$", intToUtf8(armados, multiple = TRUE),
                             perl = TRUE)
  if (length(armados) && all(armados < 128L | marcas |
                             armados %in% .ftfy_tablas_por_caracter$universo)) {
    return(FALSE)
  }
  propias <- consumidas & ce >= 0x80L
  if (!any(propias)) return(FALSE)
  acusadas <- .ftfy_posiciones_acusadas(ce, usar_extensiones)
  # Una unidad que decodifica a uno de sus propios caracteres es una
  # restauracion (el byte A0 vuelve a ser espacio): no deja otra lectura.
  unidades <- .ftfy_unidades_utf8(ce, tabla)
  restaurada <- logical(length(ce))
  if (length(unidades$inicio)) {
    for (k in seq_along(unidades$inicio)) {
      rango <- unidades$inicio[[k]]:unidades$fin[[k]]
      if (unidades$restaurada[[k]] ||
          unidades$punto[[k]] %in% ce[rango]) {
        restaurada[rango] <- TRUE
      }
    }
  }
  # El tramo que consume una pasada es la corrida no ASCII contigua, tal como
  # la dejo la pasada anterior. Si el detector acusa en la celda entera al
  # menos una posicion del tramo que no sea un C1, el tramo es mojibake y la
  # pasada puede sostener el `reparado`: la doble codificacion de una letra
  # sola se repara aunque venga pegada a un espacio duro. Si no acusa nada, o
  # solo acusa C1, el tramo esta bien formado (la vocal, el espacio duro y la
  # ligadura) y la lectura de una pasada menos tambien es texto.
  alto <- ce >= 0x80L
  corridas <- rle(alto)
  fin <- cumsum(corridas$lengths)
  inicio <- fin - corridas$lengths + 1L
  for (k in which(corridas$values)) {
    rango <- inicio[[k]]:fin[[k]]
    tramo <- rango[propias[rango]]
    if (!length(tramo)) next
    if (all(restaurada[tramo])) next
    # La ultima posicion del tramo es la que la segunda pasada lee como
    # continuacion para armar el caracter. Si es un C1, la regla del C1 ya
    # decidio que sin evidencia independiente la lectura que lo consume es la
    # unica; si es una letra y lo unico acusado es esa ultima letra con su
    # espacio (la ligadura OE), el tramo esta bien formado y la otra lectura
    # tambien es texto.
    ultimo <- tramo[[length(tramo)]]
    if (ce[ultimo] >= 0x80L && ce[ultimo] <= 0x9fL &&
        .ftfy_c1_decide_tramo(tramo, ultimo, ce, unidades)) {
      next
    }
    cuna <- tramo[tramo < ultimo]
    evidencia <- any(acusadas[cuna])
    # La ultima posicion tambien es evidencia si es un caracter que la tabla
    # lee como byte inicial de una secuencia (la A con circunflejo del chi
    # cuadrado); la ligadura OE y una letra acentuada cualquiera no lo son en
    # Windows-1252.
    inicios <- if (!is.null(tabla)) .ftfy_iniciales_por_tabla[[tabla]] else NULL
    if (!evidencia && length(inicios) &&
        acusadas[[ultimo]] && ce[ultimo] %in% inicios) {
      evidencia <- TRUE
    }
    if (!evidencia) return(TRUE)
  }
  FALSE
}
.ftfy_segunda_pasada_sin_acusar <- function(pasos_celdas,
                                            usar_extensiones = TRUE,
                                            cps_celda = NULL,
                                            salida = NULL) {
  if (length(pasos_celdas) < 2L) return(FALSE)
  primera <- pasos_celdas[[1L]]$paso
  tabla_primera <- if (!is.null(primera) && startsWith(primera, "encode:")) {
    sub("^encode:([^;]+);.*$", "\\1", primera)
  }
  evidencia_c1 <- !is.null(cps_celda) &&
    length(.ftfy_c1_como_dato(cps_celda, salida, tabla_primera)) > 0L
  for (k in 2:length(pasos_celdas)) {
    paso <- pasos_celdas[[k]]$paso
    # Convertir un control C1 a su equivalente de Windows-1252, restaurar un
    # byte A0 como espacio, o volver por el camino de latin-1, no es decodificar
    # mojibake: puede destruir un C1 o un espacio que la pasada anterior dejo
    # como dato. No sostiene un `reparado`. La reparacion por subcadenas si
    # decodifica: cada tramo que consume se juzga como el de cualquier otra
    # pasada (una palabra rota una vez y otra dos, en la misma celda, tienen
    # cada una su lectura).
    if (identical(paso, "fix_c1_controls") ||
        identical(paso, "encode:latin-1;decode:windows-1252") ||
        grepl("restore_byte_a0", paso, fixed = TRUE, useBytes = TRUE)) {
      return(TRUE)
    }
    if (evidencia_c1 &&
        .ftfy_paso_consume_c1_continuacion(pasos_celdas[[k]]$antes,
                                           pasos_celdas[[k]]$despues)) {
      return(TRUE)
    }
    tabla <- if (!is.null(paso) && startsWith(paso, "encode:")) {
      sub("^encode:([^;]+);.*$", "\\1", paso)
    } else {
      NULL
    }
    if (.ftfy_paso_sin_acusar(pasos_celdas[[k]]$antes,
                              pasos_celdas[[k]]$despues, tabla,
                              usar_extensiones, cps_celda)) {
      return(TRUE)
    }
  }
  FALSE
}
# Un paso que consume como continuacion un C1 que la celda trae como dato en
# otra parte: la secuencia valida que lo lee lo convierte en una letra, pero la
# celda ya mostro que un C1 puede ser dato. No es una segunda pasada que el
# detector sostenga.
.ftfy_paso_consume_c1_continuacion <- function(antes, despues) {
  ce <- .codigos_decodificables(antes)
  cs <- .codigos_decodificables(despues)
  if (is.null(ce) || is.null(cs) || identical(ce, cs)) return(FALSE)
  consumidas <- .ftfy_mascara_no_alineada(ce, cs)
  unidades <- .ftfy_unidades_utf8(ce)
  if (!length(unidades$inicio)) return(FALSE)
  for (k in seq_along(unidades$inicio)) {
    if (unidades$punto[[k]] >= 0x80L && unidades$punto[[k]] <= 0x9fL) next
    rango <- unidades$inicio[[k]]:unidades$fin[[k]]
    if (length(rango) < 2L) next
    continuaciones <- rango[-1L]
    if (any(consumidas[continuaciones] &
            ce[continuaciones] >= 0x80L & ce[continuaciones] <= 0x9fL)) {
      return(TRUE)
    }
  }
  FALSE
}
# Un C1 que la celda trae como caracter puede ser el dato (un fin de linea, un
# control de un export) y a la vez la continuacion de una secuencia UTF-8
# valida: una A con anillo y un NEL son la letra lituana con cedilla. Vale
# cualquier C1, no solo el NEL, y en una celda que se repara en cualquier
# numero de pasadas. Pero solo cuenta como posible dato si la celda da
# evidencia independiente de que trae C1 como dato: otro C1 que ninguna lectura
# consume (`.ftfy_c1_sueltos()`). Sin esa evidencia, la lectura que lo consume
# es la unica.
.ftfy_c1_en_secuencia <- function(cps, tabla = NULL) {
  # Los bytes se leen como latin-1 y Windows-1252 y, si es otra, con la tabla
  # del paso: en Windows-1250 la C con caron y un U+0081 son una letra.
  lecturas <- list(.ftfy_bytes_desde_codigos(cps))
  if (!is.null(tabla) && !tabla %in% c("latin-1", "sloppy-windows-1252") &&
      !is.null(.ftfy_tablas_bytes[[tabla]])) {
    lecturas[[2L]] <- ifelse(cps < 0x80L, cps,
                             match(cps, .ftfy_tablas_bytes[[tabla]]) + 127L)
  }
  for (bytes in lecturas) {
    if (.ftfy_c1_en_secuencia_bytes(cps, bytes)) return(TRUE)
  }
  FALSE
}
.ftfy_c1_en_secuencia_bytes <- function(cps, bytes) {
  n <- length(bytes)
  i <- 1L
  while (i <= n) {
    b <- bytes[[i]]
    if (is.na(b) || b < 0xc2L) {
      i <- i + 1L
      next
    }
    largo <- if (b <= 0xdfL) {
      2L
    } else if (b <= 0xefL) {
      3L
    } else if (b <= 0xf4L) {
      4L
    } else {
      0L
    }
    if (!largo || i + largo - 1L > n) {
      i <- i + 1L
      next
    }
    sig <- bytes[(i + 1L):(i + largo - 1L)]
    if (anyNA(sig) || !all(sig >= 0x80L & sig <= 0xbfL)) {
      i <- i + 1L
      next
    }
    continuaciones <- cps[(i + 1L):(i + largo - 1L)]
    if (any(continuaciones >= 0x80L & continuaciones <= 0x9fL)) {
      secuencia <- as.raw(bytes[i:(i + largo - 1L)])
      letra <- rawToChar(secuencia)
      Encoding(letra) <- "UTF-8"
      if (validUTF8(letra)) {
        punto <- utf8ToInt(letra)
        if (length(punto) == 1L && .ftfy_puede_ser_texto(punto) &&
            !grepl("^\\p{Cc}$", letra, perl = TRUE)) {
          return(TRUE)
        }
      }
    }
    i <- i + largo
  }
  FALSE
}
# Una celda que solo decodifica entera con MacRoman, cp437 o KOI8-R puede
# tener, pegada, una letra bien escrita que esa tabla tambien lee como UTF-8:
# una enie de MacRoman y un espacio duro, una micro, una a y una enie de cp437,
# una be y un cuadro de KOI8-R. La tabla del paso no es evidencia de que todo
# sea mojibake. La celda no sale `reparado` si una unidad de esa tabla que el
# detector no acusa sola es de dos bytes y empieza con un separador o una
# puntuacion, o los trae y lee un caracter sin sistema de escritura
# (`.ftfy_unidades_sin_ancla()`), o
# si un simbolo comun armado reemplaza una escritura que la parte legitima de
# la entrada tenia y la salida perdio. La escritura que desaparece se mira
# fuera de las corridas que el paso decodifico: las letras que trae el
# mojibake mismo (cirilicas en KOI8-R, griegas en cp437, latinas en MacRoman)
# no son texto legitimo de la celda.
.ftfy_tabla_dudosa <- function(x, salida, tabla, usar_extensiones = TRUE,
                               paso = NULL) {
  if (!tabla %in% c("macroman", "cp437", "koi8-r")) return(FALSE)
  cps <- utf8ToInt(enc2utf8(.declarar_utf8_valido(as.character(x))))
  cs <- utf8ToInt(salida)
  if (anyNA(cps) || anyNA(cs)) return(FALSE)
  if (any(cps >= 128L)) {
    unidades <- .ftfy_unidades_utf8(cps, tabla)
    sin_ancla <- NULL
    for (k in seq_along(unidades$inicio)) {
      trozo <- intToUtf8(cps[unidades$inicio[[k]]:unidades$fin[[k]]])
      if (!.ftfy_mascara_mojibake(trozo, usar_extensiones) &&
          grepl("[\\p{P}\\p{Z}]", trozo, perl = TRUE)) {
        # Un signo o un separador que abre una unidad de dos bytes es texto
        # que la tabla lee como byte inicial (la enie y el espacio duro, la raya
        # y la a acentuada). Una unidad que lee un caracter que la misma tabla
        # escribe es la primera capa de una doble codificacion (la raiz cuadrada
        # y el copyright de una e rota dos veces en MacRoman), y una letra
        # seguida de un espacio duro o de un punto medio es el mojibake de esa
        # tabla (la K y la O mayusculas cirilicas en KOI8-R): no cuentan, salvo
        # que lean un caracter sin sistema de escritura.
        if (unidades$punto[[k]] %in% .ftfy_tablas_bytes[[tabla]]) next
        if (unidades$fin[[k]] - unidades$inicio[[k]] == 1L &&
            grepl("^[\\p{P}\\p{Z}]", trozo, perl = TRUE)) {
          return(TRUE)
        }
        if (is.null(sin_ancla)) {
          sin_ancla <- .ftfy_unidades_sin_ancla(
            cps, unidades, .ftfy_posiciones_acusadas(cps, usar_extensiones),
            usar_extensiones, tabla
          )
        }
        if (sin_ancla[[k]]) return(TRUE)
      }
    }
  }
  armados <- unique(cs[!cs %in% cps])
  if (length(armados)) {
    consumidas <- NULL
    if (!is.null(paso) && startsWith(paso$paso, "encode:")) {
      tabla_paso <- sub("^encode:([^;]+);.*$", "\\1", paso$paso)
      if (identical(tabla_paso, tabla)) {
        ce <- .codigos_decodificables(paso$antes)
        cf <- .codigos_decodificables(paso$despues)
        if (!is.null(ce) && !is.null(cf) && length(ce) == length(cps)) {
          # Lo que consumio la pasada son sus unidades: alinear la entrada con
          # la salida da por intacto el caracter de una unidad que se lee a si
          # mismo (la pe y el cuadro de una letra cirilica rota dos veces en
          # KOI8-R).
          unidades_paso <- .ftfy_unidades_utf8(ce, tabla)
          consumidas <- .ftfy_mascara_no_alineada(ce, cf) |
            .ftfy_cobertura_unidades(length(ce), unidades_paso$inicio,
                                     unidades_paso$fin) > 0L
        }
      }
    }
    legitimas <- if (is.null(consumidas)) {
      .ftfy_posiciones_legitimas(cps, usar_extensiones)
    } else {
      !consumidas
    }
    # Sin informacion del paso, si no hay corrida legitima se mira la entrada
    # entera como antes. Con el paso conocido, lo que consumio no es texto
    # legitimo: si consumio todo, la entrada no tenia escritura propia.
    if (is.null(consumidas) && !any(legitimas)) {
      legitimas <- rep(TRUE, length(cps))
    }
    entrada_esc <- setdiff(.ftfy_escritura_de(unique(cps[legitimas])),
                           c("Zyyy", "Zinh", "Zzzz"))
    salida_esc <- setdiff(.ftfy_escritura_de(unique(cs)),
                          c("Zyyy", "Zinh", "Zzzz"))
    if (length(setdiff(entrada_esc, salida_esc))) return(TRUE)
    # Un simbolo comun de la entrada que no forma unidad UTF-8 y desaparece a
    # manos de una letra que arma una tabla dudosa: la tabla leyo como bytes
    # un texto que ya estaba escrito.
    unidades <- .ftfy_unidades_utf8(cps)
    cubierto <- .ftfy_cobertura_unidades(length(cps), unidades$inicio,
                                         unidades$fin) > 0L
    comunes <- cps >= 128L & !cubierto &
      .ftfy_escritura_de(cps) %in% c("Zyyy")
    if (!is.null(consumidas)) comunes <- comunes & !consumidas
    # Un simbolo que sigue en la salida no desaparecio: la tabla no lo leyo
    # como byte, aunque una letra armada venga de la misma corrida.
    comunes <- comunes & !(cps %in% cs)
    extensiones <- .ftfy_extensiones_de(armados)
    letra <- vapply(extensiones, function(e) {
      !all(e %in% c("Zyyy", "Zinh"))
    }, logical(1L))
    if (any(comunes) && any(letra)) return(TRUE)
  }
  FALSE
}
# Las lecturas que se miran sobre la salida y sobre la celda entera: una
# pasada mas, y el C1 suelto como dato. Un C1 suelto junto al mojibake puede
# ser el signo de Windows-1252 que una lectura como latin-1 dejo como control,
# o un control que estaba en el dato (un NEL de fin de linea): con los C1
# sueltos apartados -un control ASCII que la celda no trae ocupa su lugar- se
# repara el resto y se los devuelve. Si eso da otro texto y repara algo, las
# dos lecturas valen. Una celda cuyo unico arreglo son sus C1 ("Hola" + U+0093
# + "mundo" + U+0094) no tiene otra reparacion: apartados, no queda nada que
# reparar, y sale `reparado` como siempre. Si todos los pasos decodificaron la
# celda entera con una tabla no hay C1 suelto que mirar: con uno, los bytes de
# la primera pasada no habrian sido UTF-8.
.ftfy_lectura_unica <- function(x, salida, pasos = character(),
                                max_iteraciones = 20L,
                                usar_extensiones_inicial = TRUE,
                                pasos_celdas = NULL) {
  # La propia lectura tampoco vale si arma algo que no puede ser texto y que la
  # celda no traia: un punto sin asignar o un no caracter. Un nombre hebreo roto
  # en ISO-8859-2 entre palabras latinas salia, leido en Windows-1252, como dos
  # puntos sin asignar. Lo que la celda ya traia (un emoji mas nuevo que la
  # tabla de propiedades de PCRE) no cuenta.
  # Hasta U+036F (latin, IPA y las marcas de combinacion) no hay puntos sin
  # asignar ni no caracteres: sin nada mas alto no hace falta mirar.
  cs <- utf8ToInt(salida)
  if (!anyNA(cs) && any(cs >= 0x370L) &&
      (!all(.ftfy_puede_ser_texto(cs)) || grepl("\\p{Cn}", salida, perl = TRUE))) {
    ce <- utf8ToInt(enc2utf8(.declarar_utf8_valido(as.character(x))))
    armados <- setdiff(cs, ce)
    if (length(armados) &&
        (!all(.ftfy_puede_ser_texto(armados)) ||
         any(grepl("^\\p{Cn}$", intToUtf8(armados, multiple = TRUE), perl = TRUE)))) {
      return(FALSE)
    }
  }
  entrada <- enc2utf8(.declarar_utf8_valido(as.character(x)))
  cps <- utf8ToInt(entrada)
  # Una segunda pasada solo sostiene el `reparado` si consume un tramo que el
  # detector acusa en la celda entera: si consume letras que la pasada anterior
  # dejo bien formadas, la lectura de una pasada menos tambien es texto.
  if (!is.null(pasos_celdas) &&
      .ftfy_segunda_pasada_sin_acusar(pasos_celdas, usar_extensiones_inicial,
                                      cps, salida)) {
    return(FALSE)
  }
  if (.ftfy_otra_pasada(salida)) return(FALSE)
  # Un C1 como continuacion de una secuencia valida es posible dato solo con
  # evidencia independiente de C1 en la celda: otro C1 que ninguna lectura
  # consume. Sin esa evidencia, la lectura que lo consume es la unica. Vale
  # para cualquier C1 y para cualquier numero de pasadas.
  tabla_primera <- if (length(pasos) && startsWith(pasos[[1L]], "encode:")) {
    sub("^encode:([^;]+);.*$", "\\1", pasos[[1L]])
  }
  if (!anyNA(cps) && .ftfy_c1_en_secuencia(cps, tabla_primera) &&
      length(.ftfy_c1_como_dato(cps, salida, tabla_primera))) {
    return(FALSE)
  }
  if (all(grepl(";decode:utf-8(-variants)?$", pasos))) return(TRUE)
  if (anyNA(cps)) return(TRUE)
  sueltos <- .ftfy_c1_sueltos(cps)
  if (!length(sueltos)) return(TRUE)
  marcador <- setdiff(c(2:8, 14:31), cps)
  if (!length(marcador)) return(FALSE)
  marcador <- marcador[[1L]]
  apartado <- cps
  apartado[sueltos] <- marcador
  otra <- utf8ToInt(.ftfy_reparar_entera(intToUtf8(apartado), max_iteraciones,
                                         usar_extensiones_inicial)$texto)
  lugares <- which(otra == marcador)
  if (anyNA(otra) || length(lugares) != length(sueltos)) return(FALSE)
  otra[lugares] <- cps[sueltos]
  otra <- intToUtf8(otra)
  identical(otra, salida) || identical(otra, entrada)
}
# La reparacion que se publica. El texto es el de la reparacion entera; el
# estado sale de comparar las dos salidas, en el unico punto por el que pasan
# todos los caminos: `reparado` solo si decodificar la celda entera no cambio
# nada que el detector no acuse, no quedo ninguna unidad sin decodificar y el
# detector no acusa nada en la salida. Si no, `reparado_parcialmente`: el plan
# no la aplica sola y el texto queda como propuesta.
#
# Y `reparado` solo si la reparacion es unica: ninguna otra lectura de los
# mismos bytes que el motor ya considera da otro texto. Las otras lecturas son
# otra tabla en una pasada (`.ftfy_un_paso_tablas()`, tambien dentro de una
# subcadena), una pasada mas sobre la salida y el control C1 suelto leido como
# dato (`.ftfy_lectura_unica()`). Con dos lecturas el texto queda como
# propuesta y el estado lo dice. `unica` es para la reparacion por subcadenas;
# `.ftfy_reparar_uno()` no lo devuelve.
.ftfy_reparar_juzgado <- function(x, max_iteraciones = 20L,
                                  usar_extensiones_inicial = TRUE) {
  acusado <- .ftfy_reparar_acusado(x, max_iteraciones, usar_extensiones_inicial)
  primer_paso <- acusado$primer_paso
  acusado$primer_paso <- NULL
  # `distinta` dice si el camino acusado llego a una lectura completa distinta
  # de la celda entera: esa es otra lectura probada. Si el camino acusado no
  # termino (salio parcial), su texto no es una lectura y la celda entera se
  # juzga sola.
  distinta <- FALSE
  sin_acusado <- FALSE
  if (!isTRUE(acusado$aparto)) {
    # Sin nada apartado, las dos reparaciones son la misma.
    acusado$aparto <- NULL
    resultado <- acusado
  } else {
    resultado <- .ftfy_reparar_entera(x, max_iteraciones, usar_extensiones_inicial,
                                      primer_paso = primer_paso)
    if (identical(resultado$estado, "reparado") &&
        !(identical(acusado$texto, resultado$texto) &&
            identical(acusado$estado, "reparado"))) {
      # Que la celda entera y el camino acusado den textos distintos es una
      # lectura de mas: la celda queda parcial. Ninguna regla la sube a
      # `reparado`; las de abajo solo la bajan.
      resultado$estado <- "reparado_parcialmente"
      sin_acusado <- TRUE
      distinta <- identical(acusado$estado, "reparado") &&
        !identical(acusado$texto, resultado$texto)
    }
  }
  otra_lectura <- isTRUE(resultado$otra_lectura)
  resultado$otra_lectura <- NULL
  pasos_celdas <- resultado$pasos_celdas
  resultado$pasos_celdas <- NULL
  # Una corrida que el detector no acusa y que, leida como bytes, forma una
  # letra o un caracter de uso privado es texto posible: si la reparacion
  # entera la decodifico junto al mojibake, hay una lectura de una pasada menos
  # (la A con anillo y el NEL, la o con circunflejo y los tres euros) y la
  # celda no sale `reparado`.
  # Las reglas de abajo juzgan la lectura de la celda entera: la que salio
  # `reparado` y la que quedo parcial solo porque el camino acusado no termino
  # (`sola`). No es sola si el camino acusado dio el mismo texto (lo que dejo
  # sin decodificar sigue en la lectura entera), ni si la lectura entera
  # consume un espacio duro o un guion blando que el camino acusado dejo (la e
  # con circunflejo, el guion blando y el no que se leen como un simbolo).
  invisibles <- function(t) sum(utf8ToInt(t) %in% c(0xA0L, 0xADL))
  sola <- sin_acusado && !distinta &&
    !identical(acusado$texto, resultado$texto) &&
    invisibles(resultado$texto) >= invisibles(acusado$texto)
  juzgar <- identical(resultado$estado, "reparado") || sola
  arrastre <- juzgar &&
    .ftfy_decodificacion_arrastra(x, usar_extensiones_inicial, letras = TRUE)
  tabla_paso <- if (length(resultado$pasos) &&
                    startsWith(resultado$pasos[[1L]], "encode:")) {
    sub("^encode:([^;]+);.*$", "\\1", resultado$pasos[[1L]])
  } else {
    ""
  }
  dudosa <- juzgar &&
    .ftfy_tabla_dudosa(x, resultado$texto, tabla_paso, usar_extensiones_inicial,
                       if (length(pasos_celdas)) {
                         pasos_celdas[[1L]]
                       } else {
                         NULL
                       })
  # `unica` es para cuando la celda se juzga dentro de otra
  # (`decode_inconsistent_utf8` repara cada subcadena por separado). Sale
  # FALSE si hay otra lectura probada (la del camino acusado o la de alguna
  # regla de abajo) o si la reparacion de la subcadena misma no termino. Que
  # solo el camino acusado no terminara no prueba otra lectura de la celda:
  # la de la celda entera se juzga sola, y `sola` lo dice para que quien junta
  # las subcadenas mire las demas.
  resultado$unica <- juzgar
  if (juzgar &&
      (otra_lectura || arrastre || dudosa ||
         !.ftfy_lectura_unica(x, resultado$texto, resultado$pasos,
                              max_iteraciones,
                              usar_extensiones_inicial, pasos_celdas))) {
    resultado$estado <- "reparado_parcialmente"
    resultado$unica <- FALSE
  }
  resultado$sola <- isTRUE(resultado$unica) &&
    !identical(resultado$estado, "reparado")
  # Y sale sola solo si lee texto de una escritura: un caracter sin sistema de
  # escritura o dos escrituras (un ideograma entre letras latinas) no son una
  # lectura que la celda pueda tomar sin otra prueba.
  if (isTRUE(resultado$sola)) {
    escrituras <- .ftfy_escritura_de(utf8ToInt(resultado$texto))
    if (any(escrituras == "Zzzz") ||
        length(unique(setdiff(escrituras, c("Zyyy", "Zinh")))) > 1L) {
      resultado$unica <- FALSE
      resultado$sola <- FALSE
    }
  }
  resultado
}
.ftfy_reparar_uno <- function(x, max_iteraciones = 20L,
                              usar_extensiones_inicial = TRUE) {
  resultado <- .ftfy_reparar_juzgado(x, max_iteraciones, usar_extensiones_inicial)
  resultado$unica <- NULL
  resultado$sola <- NULL
  resultado
}
# Tablas que la reparacion no usa pero con las que la comprobacion de lo que
# queda roto lee la salida (`.ftfy_queda_roto()`): los caracteres de los bytes
# 80 a FF de cp866, cp850, Windows-1256, ISO-8859-5 e ISO-8859-7 (NA donde la
# tabla no define el byte).
.ftfy_tablas_ajenas <- list(
  `cp866` = as.integer(c(
    1040, 1041, 1042, 1043, 1044, 1045, 1046, 1047, 1048, 1049, 1050, 1051,
    1052, 1053, 1054, 1055, 1056, 1057, 1058, 1059, 1060, 1061, 1062, 1063,
    1064, 1065, 1066, 1067, 1068, 1069, 1070, 1071, 1072, 1073, 1074, 1075,
    1076, 1077, 1078, 1079, 1080, 1081, 1082, 1083, 1084, 1085, 1086, 1087,
    9617, 9618, 9619, 9474, 9508, 9569, 9570, 9558, 9557, 9571, 9553, 9559,
    9565, 9564, 9563, 9488, 9492, 9524, 9516, 9500, 9472, 9532, 9566, 9567,
    9562, 9556, 9577, 9574, 9568, 9552, 9580, 9575, 9576, 9572, 9573, 9561,
    9560, 9554, 9555, 9579, 9578, 9496, 9484, 9608, 9604, 9612, 9616, 9600,
    1088, 1089, 1090, 1091, 1092, 1093, 1094, 1095, 1096, 1097, 1098, 1099,
    1100, 1101, 1102, 1103, 1025, 1105, 1028, 1108, 1031, 1111, 1038, 1118,
    176, 8729, 183, 8730, 8470, 164, 9632, 160
  )),
  `cp850` = as.integer(c(
    199, 252, 233, 226, 228, 224, 229, 231, 234, 235, 232, 239, 238, 236,
    196, 197, 201, 230, 198, 244, 246, 242, 251, 249, 255, 214, 220, 248,
    163, 216, 215, 402, 225, 237, 243, 250, 241, 209, 170, 186, 191, 174,
    172, 189, 188, 161, 171, 187, 9617, 9618, 9619, 9474, 9508, 193, 194,
    192, 169, 9571, 9553, 9559, 9565, 162, 165, 9488, 9492, 9524, 9516,
    9500, 9472, 9532, 227, 195, 9562, 9556, 9577, 9574, 9568, 9552, 9580,
    164, 240, 208, 202, 203, 200, 305, 205, 206, 207, 9496, 9484, 9608,
    9604, 166, 204, 9600, 211, 223, 212, 210, 245, 213, 181, 254, 222, 218,
    219, 217, 253, 221, 175, 180, 173, 177, 8215, 190, 182, 167, 247, 184,
    176, 168, 183, 185, 179, 178, 9632, 160
  )),
  `windows-1256` = as.integer(c(
    8364, 1662, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, 1657, 8249,
    338, 1670, 1688, 1672, 1711, 8216, 8217, 8220, 8221, 8226, 8211, 8212,
    1705, 8482, 1681, 8250, 339, 8204, 8205, 1722, 160, 1548, 162, 163,
    164, 165, 166, 167, 168, 169, 1726, 171, 172, 173, 174, 175, 176, 177,
    178, 179, 180, 181, 182, 183, 184, 185, 1563, 187, 188, 189, 190, 1567,
    1729, 1569, 1570, 1571, 1572, 1573, 1574, 1575, 1576, 1577, 1578, 1579,
    1580, 1581, 1582, 1583, 1584, 1585, 1586, 1587, 1588, 1589, 1590, 215,
    1591, 1592, 1593, 1594, 1600, 1601, 1602, 1603, 224, 1604, 226, 1605,
    1606, 1607, 1608, 231, 232, 233, 234, 235, 1609, 1610, 238, 239, 1611,
    1612, 1613, 1614, 244, 1615, 1616, 247, 1617, 249, 1618, 251, 252,
    8206, 8207, 1746
  )),
  `iso-8859-5` = as.integer(c(
    128, 129, 130, 131, 132, 133, 134, 135, 136, 137, 138, 139, 140, 141,
    142, 143, 144, 145, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155,
    156, 157, 158, 159, 160, 1025, 1026, 1027, 1028, 1029, 1030, 1031,
    1032, 1033, 1034, 1035, 1036, 173, 1038, 1039, 1040, 1041, 1042, 1043,
    1044, 1045, 1046, 1047, 1048, 1049, 1050, 1051, 1052, 1053, 1054, 1055,
    1056, 1057, 1058, 1059, 1060, 1061, 1062, 1063, 1064, 1065, 1066, 1067,
    1068, 1069, 1070, 1071, 1072, 1073, 1074, 1075, 1076, 1077, 1078, 1079,
    1080, 1081, 1082, 1083, 1084, 1085, 1086, 1087, 1088, 1089, 1090, 1091,
    1092, 1093, 1094, 1095, 1096, 1097, 1098, 1099, 1100, 1101, 1102, 1103,
    8470, 1105, 1106, 1107, 1108, 1109, 1110, 1111, 1112, 1113, 1114, 1115,
    1116, 167, 1118, 1119
  )),
  `iso-8859-7` = as.integer(c(
    128, 129, 130, 131, 132, 133, 134, 135, 136, 137, 138, 139, 140, 141,
    142, 143, 144, 145, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155,
    156, 157, 158, 159, 160, 8216, 8217, 163, 8364, 8367, 166, 167, 168,
    169, 890, 171, 172, 173, NA, 8213, 176, 177, 178, 179, 900, 901, 902,
    183, 904, 905, 906, 187, 908, 189, 910, 911, 912, 913, 914, 915, 916,
    917, 918, 919, 920, 921, 922, 923, 924, 925, 926, 927, 928, 929, NA,
    931, 932, 933, 934, 935, 936, 937, 938, 939, 940, 941, 942, 943, 944,
    945, 946, 947, 948, 949, 950, 951, 952, 953, 954, 955, 956, 957, 958,
    959, 960, 961, 962, 963, 964, 965, 966, 967, 968, 969, 970, 971, 972,
    973, 974, NA
  ))
)
# Lo que queda en una salida se mide con las mismas tablas con que se repara.
# No cambia el estado de la reparacion -cada endurecimiento encontraba texto
# legitimo que se lee igual: diagramas con cuadros, etiquetas cirilicas con
# espacio duro-: es un aviso que `aplicar()` cuenta sobre lo que la accion
# cambio (`.aviso_tramo_roto()`) y publica en la justificacion del registro.
# Se lee con
# todas las tablas de la reparacion, tambien KOI8-R, cp437 y MacRoman, y con
# las de `.ftfy_tablas_ajenas`, que la reparacion no usa pero con las que una
# cola pudo romperse pegada a una parte que si se reparo. Si una tabla lee un
# tramo de la salida como secuencias UTF-8 y lo que lee se vuelve a leer, esa
# corrida sigue rota al menos dos veces (una palabra rota dos veces con KOI8-R
# o cp866 pegada a una palabra hebrea que la reparacion por subcadenas si
# decodifico). Solo cuenta lo que esta escrito: un espacio comun no se repone
# como espacio duro (la `n`, un espacio y la `b` cirilicas rotas una vez se
# leian, en KOI8-R y reponiendo los espacios, como una `Pi` y un espacio
# duro), y un espacio duro escrito en la salida no hace de continuacion (en
# ruso tipografiado va despues de cada palabra de una letra, y `a`, un espacio
# duro y `T` se leian en ISO-8859-5 como una `R` cirilica). El espacio duro que
# aparece al leer, en cambio, si continua: la `a` con grave rota con latin-1 y
# despues con KOI8-R se lee primero como `A` con tilde y un espacio duro. La
# segunda lectura vale con la misma tabla, o con otra si algo de lo que arma lo
# escribe alguna de las tablas web (una `e` acentuada junto a dos ideogramas):
# unos cuadros de un diagrama se leen con cp437 y despues con KOI8-R como una
# letra que ninguna escribe. Y no vale si arma un control C1, que no es texto
# (una etiqueta griega `Xi`, comilla, `Beta`, comilla). Una capa sola no
# alcanza: una letra legitima pegada a un signo (la E con agudo y el guion
# blando) tambien se lee como otra letra.
.ftfy_queda_roto <- function(texto) {
  cps <- utf8ToInt(texto)
  n <- length(cps)
  if (anyNA(cps) || n < 4L) return(FALSE)
  tablas <- c(names(.ftfy_tablas_bytes), names(.ftfy_tablas_ajenas))
  unidades_escritas <- function(cps, tabla, visible) {
    unidades <- if (tabla %in% names(.ftfy_tablas_bytes)) {
      .ftfy_unidades_utf8(cps, tabla)
    } else {
      .ftfy_unidades_utf8(cps, mapa = .ftfy_tablas_ajenas[[tabla]])
    }
    escritas <- !unidades$restaurada
    if (visible) {
      escritas <- escritas & vapply(
        seq_along(unidades$inicio), function(k) {
          !any(cps[(unidades$inicio[[k]] + 1L):unidades$fin[[k]]] == 0xA0L)
        }, logical(1L)
      )
    }
    list(inicio = unidades$inicio[escritas], fin = unidades$fin[escritas],
         punto = unidades$punto[escritas])
  }
  for (tabla in tablas) {
    # Sin un byte inicial seguido de una continuacion la tabla no lee nada.
    mapa <- if (tabla %in% names(.ftfy_tablas_bytes)) {
      .ftfy_tablas_bytes[[tabla]]
    } else {
      .ftfy_tablas_ajenas[[tabla]]
    }
    if (!any(cps[-n] %in% mapa[(0xc2L:0xf4L) - 127L] &
             cps[-1L] %in% mapa[1:64])) {
      next
    }
    unidades <- unidades_escritas(cps, tabla, TRUE)
    if (!length(unidades$inicio)) next
    orden <- .orden_por_bytes(unidades$inicio)
    inicio <- unidades$inicio[orden]
    fin <- unidades$fin[orden]
    punto <- unidades$punto[orden]
    tramo <- cumsum(c(TRUE, inicio[-1L] != fin[-length(fin)] + 1L))
    for (k in unique(tramo)) {
      leido <- punto[tramo == k]
      if (length(leido) < 2L) next
      for (otra in tablas) {
        segunda <- unidades_escritas(leido, otra, FALSE)$punto
        if (!length(segunda) || any(segunda >= 0x80L & segunda <= 0x9fL)) next
        if (identical(otra, tabla) ||
            any(segunda < 128L |
                  segunda %in% .ftfy_tablas_por_caracter$universo)) {
          return(TRUE)
        }
      }
    }
  }
  FALSE
}
.ftfy_estado_agregado <- function(estados) {
  estados <- estados[!is.na(estados)]
  if (!length(estados) || all(estados == "no_parece_roto")) return("no_parece_roto")
  if (any(estados == "reparado_parcialmente")) return("reparado_parcialmente")
  if (any(estados == "no_se_pudo") && any(estados == "reparado")) {
    return("reparado_parcialmente")
  }
  if (any(estados == "reparado")) return("reparado")
  "no_se_pudo"
}
.ftfy_mascaras_codificacion <- function(valores, reparados, estados) {
  reparables <- !is.na(reparados) & !is.na(valores) & reparados != valores &
    estados == "reparado"
  parciales <- !is.na(reparados) & !is.na(valores) & reparados != valores &
    estados == "reparado_parcialmente"
  irreparables <- !is.na(valores) & grepl("\uFFFD", valores, fixed = TRUE)
  no_se_pudo <- !is.na(valores) & !is.na(estados) & estados == "no_se_pudo"
  list(
    reparables = reparables,
    parciales = parciales,
    irreparables = irreparables,
    no_se_pudo = no_se_pudo,
    afectados = reparables | parciales | irreparables | no_se_pudo
  )
}
.ftfy_evidencia_codificacion <- function(valores, reparados, estados,
                                         afectados, irreparables = NULL) {
  indices <- which(afectados & !is.na(valores))
  if (!length(indices)) return("")
  if (is.null(irreparables)) {
    irreparables <- !is.na(valores) &
      grepl("\uFFFD", valores, fixed = TRUE)
  }
  claves <- .clave_bytes(valores[indices])
  indices <- utils::head(indices[!duplicated(claves)], 5L)
  origenes <- vapply(
    indices, function(i) .comillas_sin_locale(valores[[i]], quote = '"'),
    character(1L)
  )
  evidencias <- vapply(indices, function(i) {
    origen <- .comillas_sin_locale(valores[[i]], quote = '"')
    estado <- as.character(estados[[i]])
    if (isTRUE(estado %in% c("reparado", "reparado_parcialmente"))) {
      paste0(origen, " -> ",
             .comillas_sin_locale(reparados[[i]], quote = '"'),
             " [", estados[[i]], "]")
    } else if (isTRUE(irreparables[[i]])) {
      paste0(origen, " (contiene un car\u00e1cter de reemplazo irrecuperable)")
    } else {
      # El mismo texto que ya publicaba el camino sin vocabulario: la evidencia
      # es un dato del perfil, y cambiarle la puntuacion la vuelve otra al
      # comparar dos perfiles.
      paste0(origen, " (mal convertido; el motor no pudo repararlo)")
    }
  }, character(1L))
  paste(evidencias[!duplicated(origenes)], collapse = "; ")
}
# Los valores que el detector marca, antes de intentar repararlos: todo lo que
# el diagnostico puede acusar.
.codificacion_rota_candidata <- function(valores) {
  presentes <- !is.na(valores)
  detectados <- rep(FALSE, length(valores))
  if (any(presentes)) {
    detectados[presentes] <- .ftfy_mascara_mojibake(valores[presentes])
  }
  detectados | (presentes & grepl("\uFFFD", valores, fixed = TRUE))
}

.analizar_codificacion <- function(textos, max_iteraciones = 20L) {
  valores <- as.character(textos)
  reparados <- rep(NA_character_, length(valores))
  estados <- rep(NA_character_, length(valores))
  pasos <- vector("list", length(valores))
  consumidas <- vector("list", length(valores))
  # El hallazgo `codificacion_rota` se publica: lo decide el detector
  # completo, sin el prefiltro de `.ftfy_mascara_candidatos()`. El prefiltro
  # cubre toda celda que la reparacion cambia, que es lo que necesitan las
  # protecciones de `aplicar()`, pero no toda celda que el detector marca
  # ("\u0153 " es una).
  detectados <- .codificacion_rota_candidata(valores)
  candidatos <- which(detectados)
  if (length(candidatos)) {
    unicos <- unique(valores[candidatos])
    resultados <- lapply(
      unicos, .ftfy_reparar_uno, max_iteraciones = max_iteraciones
    )
    con_perdida <- grepl("\uFFFD", unicos, fixed = TRUE)
    if (any(con_perdida)) {
      resultados[con_perdida] <- lapply(which(con_perdida), function(i) {
        z <- resultados[[i]]
        if (identical(z$estado, "no_parece_roto") &&
            identical(z$texto, unicos[[i]])) {
          z$estado <- "no_se_pudo"
        }
        z
      })
    }
    mapa <- match(valores[candidatos], unicos)
    reparados[candidatos] <- vapply(resultados[mapa], function(z) z[["texto"]], character(1L))
    estados[candidatos] <- vapply(resultados[mapa], function(z) z[["estado"]], character(1L))
    pasos[candidatos] <- lapply(resultados[mapa], function(z) z[["pasos"]])
    consumidas[candidatos] <- lapply(resultados[mapa], function(z) z[["consumidas"]])
  }
  clasificacion <- .ftfy_mascaras_codificacion(valores, reparados, estados)
  reparables <- clasificacion$reparables
  parciales <- clasificacion$parciales
  irreparables <- clasificacion$irreparables
  # El motor puede reconocer un texto mal convertido y no poder repararlo sin que
  # traiga el caracter de reemplazo. Quedaba fuera de los afectados: el perfil
  # publicaba `n_codificacion_no_se_pudo = 1` y `estado = "no_se_pudo"`, y sin
  # embargo ningun hallazgo ni accion. Ahora cuenta, una sola vez por valor.
  no_se_pudo <- clasificacion$no_se_pudo
  afectados <- clasificacion$afectados
  evidencia <- .ftfy_evidencia_codificacion(
    valores, reparados, estados, afectados, irreparables
  )
  list(n = sum(afectados), n_reparables = sum(reparables),
       n_reparables_parcialmente = sum(parciales), n_irreparables = sum(irreparables),
       n_no_se_pudo = sum(no_se_pudo), evidencia = evidencia,
       reparados = reparados, estados = estados, pasos = pasos,
       afectados = afectados, candidatos = detectados, valores = valores,
       consumidas = consumidas,
       estado = .ftfy_estado_agregado(estados))
}
