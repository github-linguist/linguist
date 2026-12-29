module Linguist
  module Strategy
    class Modeline
      # These regexes must not use lookarounds, possessive quantifiers, atomic groups or
      # Ruby-only flags. That keeps them linear-time in Ruby and compatible with the Go and
      # Rust regex engines. Check with `script/check-regex-compatibility`.

      # Name of the Emacs major-mode, which corresponds to syntax or filetype
      EMACS_MODE = /([^:;\s]+)/.source

      # A mode name touching the closing delimiter can't end in `-` or `*`. Don't allow stuff
      # like `ruby--*-` to match; it'll invalidate the mode. Emacs has no problems reading
      # `ruby --*-`, however.
      EMACS_MODE_TOUCHING_END = /([^:;\s]*[^-*:;\s])-\*-/.source

      # Short form: `-*- ruby -*-`
      EMACS_SHORT_FORM = /[ \t]*(?:#{EMACS_MODE}[ \t]+-\*-|#{EMACS_MODE_TOUCHING_END})/.source

      # Longer form: `-*- foo:bar; mode: ruby; -*-` or `-*-mode:ruby-*-`
      EMACS_MODE_VARIABLE = /(?:.*?[ \t;])?[ \t]*mode[ \t]*:[ \t]*/.source
      EMACS_LONG_FORM = /#{EMACS_MODE_VARIABLE}(?:#{EMACS_MODE}[ \t;].*?-\*-|#{EMACS_MODE_TOUCHING_END})/.source

      EMACS_MODELINE = /(?i)-\*-(?:#{EMACS_SHORT_FORM}|#{EMACS_LONG_FORM})/

      # Start of a Vim modeline (syntax documented in E520): `vi:`, `vim:`, `Vim:`,
      # a versioned `vim<700:`, or ` ex:` which requires leading whitespace to avoid
      # matching stuff like "lex:".
      VIM_PREFIX = /(?:(?:^|[ \t])(?:vi(?:m(?:[<=>]?[0-9]+)?)?|Vim(?:[<=>]?[0-9]+)?)|[ \t]ex):/.source

      # An option's value. An unescaped colon ends it, and escaped characters don't:
      # `titlestring=\ ft=sh` is read by Vim as { titlestring: " ft=sh" }.
      VIM_VALUE = /(?:[^\\\s:]|\\.)*/.source

      # Only the filetype allows whitespace before `=`. Allowing it here would make the
      # option list ambiguous, as the whitespace could also be a separator.
      VIM_OPTION = /(?:\w+|\w*=#{VIM_VALUE})/.source

      # Any option name except `se` and `set`, which begin the set form.
      VIM_NOT_SET = /(?:[^\Ws]\w*|s(?:[^\We]\w*)?|se(?:[^\Wt]\w*|t\w+))/.source

      VIM_FILETYPE = /(?:filetype|ft|syntax)[ \t]*=(\w+)/.source

      # `vim: set ft=ruby:` is partly compatible with older versions of Vi. Options are
      # separated by whitespace, and a colon is required to end them.
      VIM_SET_FORM = /[ \t]*set?[ \t]+(?:#{VIM_OPTION}[ \t]+)*#{VIM_FILETYPE}(?:[ \t][^\r\n:]*)?:/.source

      # `vim: ft=ruby` or `vim:noai:ts=4 ft=ruby`. Options are separated by whitespace or
      # colons. The first option can't be `se` or `set` followed by whitespace.
      VIM_FIRST_OPTION = /(?:#{VIM_NOT_SET}(?:=#{VIM_VALUE})?|(?:set?)?=#{VIM_VALUE})/.source
      VIM_LEAD = /(?:#{VIM_FIRST_OPTION}[ \t:]+|set?:[ \t:]*|:[ \t:]*)/.source
      VIM_FORM = /[ \t]*(?:#{VIM_LEAD}(?:#{VIM_OPTION}[ \t:]+)*)?#{VIM_FILETYPE}(?:[\s:]|\z)/.source

      VIM_MODELINE = /#{VIM_PREFIX}(?:#{VIM_SET_FORM}|#{VIM_FORM})/

      private_constant :EMACS_MODE, :EMACS_MODE_TOUCHING_END, :EMACS_SHORT_FORM, :EMACS_MODE_VARIABLE,
                       :EMACS_LONG_FORM, :VIM_PREFIX, :VIM_VALUE, :VIM_OPTION, :VIM_NOT_SET, :VIM_FILETYPE,
                       :VIM_SET_FORM, :VIM_FIRST_OPTION, :VIM_LEAD, :VIM_FORM

      MODELINES = [EMACS_MODELINE, VIM_MODELINE]

      # Scope of the search for modelines
      # Number of lines to check at the beginning and at the end of the file
      SEARCH_SCOPE = 5

      # Public: Detects language based on Vim and Emacs modelines
      #
      # blob               - An object that quacks like a blob.
      #
      # Examples
      #
      #   Modeline.call(FileBlob.new("path/to/file"))
      #
      # Returns an Array with one Language if the blob has a Vim or Emacs modeline
      # that matches a Language name or alias. Returns an empty array if no match.
      def self.call(blob, _ = nil)
        return [] if blob.symlink?

        header = blob.first_lines(SEARCH_SCOPE).join("\n")
        # Return early for Vimball files as their modeline will not reflect their filetype.
        return [] if header.include?("UseVimball")

        footer = blob.last_lines(SEARCH_SCOPE).join("\n")
        Array(Language.find_by_alias(modeline("#{header}\n#{footer}")))
      end

      # Public: Get the modeline from the first n-lines of the file
      #
      # Returns a String or nil
      def self.modeline(data)
        match = MODELINES.map { |regex| data.match(regex) }.reject(&:nil?).first
        match.captures.compact.first if match
      end
    end
  end
end
