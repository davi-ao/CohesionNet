.udpipe_model_cache = new.env(parent = emptyenv())

load_udpipe_model = function(language) {
  lang_key = as.character(language)
  if (exists(lang_key, envir = .udpipe_model_cache, inherits = FALSE)) {
    return(get(lang_key, envir = .udpipe_model_cache, inherits = FALSE))
  }

  model_path = switch(
    lang_key,
    '1' = './english-lines-ud-2.5-191206.udpipe',
    '2' = './portuguese-gsd-ud-2.5-191206.udpipe',
    '3' = './spanish-ancora-ud-2.5-191206.udpipe',
    stop(sprintf('Unsupported language code: "%s".', lang_key))
  )

  model = udpipe::udpipe_load_model(model_path)
  assign(lang_key, model, envir = .udpipe_model_cache)
  model
}

udpipe_parsing = function(text, language, model = NULL) {
  lang_key = as.character(language)
  if (is.null(model)) {
    model = load_udpipe_model(lang_key)
  }

  raw = udpipe::udpipe(x = text, object = model)

  word = tolower(raw$token)
  lemma = tolower(raw$lemma)
  lemma = ifelse(is.na(lemma), word, lemma)

  stem_lang = switch(
    lang_key,
    '1' = 'english',
    '2' = 'portuguese',
    '3' = 'spanish',
    stop(sprintf('Unsupported language code: "%s".', lang_key))
  )
  stem = SnowballC::wordStem(lemma, language = stem_lang)
  stem = ifelse(is.na(stem), lemma, stem)

  pos_map = c(
    ADJ = 'JJ',
    ADV = 'RB',
    NOUN = 'NN',
    NUM = 'NN',
    PROPN = 'NN',
    VERB = 'VB'
  )
  pos = unname(pos_map[raw$upos])
  pos = ifelse(is.na(pos), raw$upos, pos)

  data.frame(
    segment_id = raw$sentence_id,
    token = raw$token,
    word = word,
    lemma = lemma,
    stem = stem,
    upos = raw$upos,
    pos = pos,
    token_id = raw$token_id,
    head_token_id = raw$head_token_id,
    stringsAsFactors = FALSE
  )
}
