; Small IDL procedure whose structure literals and conditional
; expressions contain a colon followed by a minus sign. :-)

pro option_defaults, opts, verbose=verbose

  ; field:value pairs with negative numbers
  defaults = {delimiter:'', missingvalue:-999, scale:-1.0}

  ; ternary operator with a negative result
  sign = (opts.offset ge 0) ? 1:-1

  if keyword_set(verbose) then print, defaults.missingvalue * sign

end

function option_sign, value
  return, (value ge 0) ? 1:-1
end
