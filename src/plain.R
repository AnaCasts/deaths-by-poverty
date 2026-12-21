# Place names as they compare across sources: upper case, no accents, letters only
plain <- \(x) gsub("[^A-Z]", "", chartr("\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1", "AEIOUUN", toupper(x)))
