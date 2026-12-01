;;;; hex/formats.lisp — templates for common file formats, and how to recognise them
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; These are ordinary templates (see hex/struct.lisp): :structdef lists them
;;;; and a file of your own can replace any of them. :struct auto looks at how
;;;; the file begins and reads the right one, in the file's byte order.

(in-package #:lvi)

(defparameter +builtin-templates+ "
# ELF: the header, then the program and section headers its offsets lead to.
struct elf_ident {
  bytes[4] magic
  u8 class = 1:32-bit 2:64-bit
  u8 data = 1:little-endian 2:big-endian
  u8 ident_version
  u8 osabi = 0:sysv 2:netbsd 3:linux 6:solaris 9:freebsd 12:openbsd
  pad[8]
}
struct elf64 {
  elf_ident
  u16 type = 1:relocatable 2:executable 3:shared 4:core
  u16 machine = 3:x86 8:mips 20:powerpc 21:powerpc64 40:arm 62:x86_64 183:aarch64 243:riscv
  u32 version
  u64 entry
  u64 phoff -> elf64_phdr[phnum]
  u64 shoff -> elf64_shdr[shnum]
  u32 flags
  u16 ehsize
  u16 phentsize
  u16 phnum
  u16 shentsize
  u16 shnum
  u16 shstrndx
  # Where the names of the sections are: the offset held by section header shstrndx.
  let shstrtab = u64[shoff + shstrndx * shentsize + 24]
}
struct elf64_phdr {
  u32 type = 0:null 1:load 2:dynamic 3:interp 4:note 6:phdr 7:tls
  u32 flags = 1:--x 2:-w- 3:-wx 4:r-- 5:r-x 6:rw- 7:rwx
  u64 offset
  u64 vaddr
  u64 paddr
  u64 filesz
  u64 memsz
  u64 align
}
struct elf64_shdr {
  u32 name @ shstrtab
  u32 type = 0:null 1:progbits 2:symtab 3:strtab 4:rela 5:hash 6:dynamic 7:note 8:nobits 9:rel 11:dynsym
  u64 flags
  u64 addr
  u64 offset
  u64 size
  u32 link
  u32 info
  u64 addralign
  u64 entsize
}
struct elf32 {
  elf_ident
  u16 type = 1:relocatable 2:executable 3:shared 4:core
  u16 machine = 3:x86 8:mips 20:powerpc 40:arm 243:riscv
  u32 version
  u32 entry
  u32 phoff -> elf32_phdr[phnum]
  u32 shoff -> elf32_shdr[shnum]
  u32 flags
  u16 ehsize
  u16 phentsize
  u16 phnum
  u16 shentsize
  u16 shnum
  u16 shstrndx
  # Where the names of the sections are: the offset held by section header shstrndx.
  let shstrtab = u32[shoff + shstrndx * shentsize + 16]
}
struct elf32_phdr {
  u32 type = 0:null 1:load 2:dynamic 3:interp 4:note 6:phdr 7:tls
  u32 offset
  u32 vaddr
  u32 paddr
  u32 filesz
  u32 memsz
  u32 flags = 1:--x 2:-w- 3:-wx 4:r-- 5:r-x 6:rw- 7:rwx
  u32 align
}
struct elf32_shdr {
  u32 name @ shstrtab
  u32 type = 0:null 1:progbits 2:symtab 3:strtab 4:rela 5:hash 6:dynamic 7:note 8:nobits 9:rel 11:dynsym
  u32 flags
  u32 addr
  u32 offset
  u32 size
  u32 link
  u32 info
  u32 addralign
  u32 entsize
}

# Mach-O: the header and its load commands.
struct macho_cmd {
  u32 cmd = 1:segment 2:symtab 11:dysymtab 12:load_dylib 13:id_dylib 14:load_dylinker 25:segment_64 27:uuid 29:code_signature 36:version_min_macosx 38:function_starts 41:data_in_code 42:source_version 50:build_version 2147483676:rpath 2147483682:dyld_info_only 2147483688:main 2147483699:dyld_exports_trie 2147483700:dyld_chained_fixups
  u32 cmdsize
  bytes[cmdsize-8] data
}
struct macho64 {
  u32 magic
  u32 cputype = 7:x86 12:arm 18:powerpc 16777223:x86_64 16777228:arm64
  u32 cpusubtype
  u32 filetype = 1:object 2:execute 4:core 6:dylib 7:dylinker 8:bundle 10:dsym 11:kext
  u32 ncmds
  u32 sizeofcmds
  u32 flags
  u32 reserved
  macho_cmd[ncmds] cmds
}
struct macho32 {
  u32 magic
  u32 cputype = 7:x86 12:arm 18:powerpc
  u32 cpusubtype
  u32 filetype = 1:object 2:execute 4:core 6:dylib 7:dylinker 8:bundle 10:dsym 11:kext
  u32 ncmds
  u32 sizeofcmds
  u32 flags
  macho_cmd[ncmds] cmds
}
struct macho_fat_arch {
  u32be cputype = 7:x86 12:arm 18:powerpc 16777223:x86_64 16777228:arm64
  u32be cpusubtype
  u32be offset
  u32be size
  u32be align
}
struct macho_fat {
  u32be magic
  u32be narch
  macho_fat_arch[narch] archs
}

# PNG: the signature, the image header, then every chunk.
struct png_chunk {
  u32be length
  char[4] type
  bytes[length] data
  u32be crc
}
struct png {
  bytes[8] signature
  u32be ihdr_length
  char[4] ihdr_type
  u32be width
  u32be height
  u8 depth
  u8 color = 0:gray 2:rgb 3:palette 4:gray+alpha 6:rgba
  u8 compression
  u8 filter
  u8 interlace = 0:none 1:adam7
  u32be ihdr_crc
  png_chunk[*] chunks
}

# ZIP: read from the record at its end, which leads to the directory, each
# entry of which leads to the file's own header.
struct zip_local {
  u32le signature
  u16le needs
  u16le flags
  u16le method = 0:stored 8:deflate 9:deflate64 12:bzip2 14:lzma 93:zstd
  dostimele modified
  u32le crc
  u32le csize
  u32le usize
  u16le name_len
  u16le extra_len
  char[name_len] name
  bytes[extra_len] extra
}
struct zip_entry {
  u32le signature
  u16le made_by
  u16le needs
  u16le flags
  u16le method = 0:stored 8:deflate 9:deflate64 12:bzip2 14:lzma 93:zstd
  dostimele modified
  u32le crc
  u32le csize
  u32le usize
  u16le name_len
  u16le extra_len
  u16le comment_len
  u16le disk
  u16le internal_attr
  u32le external_attr
  u32le local_offset -> zip_local
  char[name_len] name
  bytes[extra_len] extra
  char[comment_len] comment
}
struct zip {
  u32le signature
  u16le disk
  u16le cd_disk
  u16le entries_here
  u16le entries
  u32le cd_size
  u32le cd_offset -> zip_entry[entries]
  u16le comment_len
  char[comment_len] comment
}

# gzip: the header, with the parts its flags say are there.
struct gzip {
  u8 id1
  u8 id2
  u8 method = 8:deflate
  u8 is_text:1
  u8 has_crc:1
  u8 has_extra:1
  u8 has_name:1
  u8 has_comment:1
  u8 reserved:3
  time32le mtime
  u8 extra_flags = 2:best 4:fastest
  u8 os = 0:fat 3:unix 7:macintosh 11:ntfs 255:unknown
  u16le extra_len if has_extra
  bytes[extra_len] extra if has_extra
  cstr name if has_name
  cstr comment if has_comment
  u16le header_crc if has_crc
}

# SQLite: the header of the database file. Every number is big-endian.
struct sqlite {
  char[16] magic
  u16be page_size
  u8 write_version = 1:journal 2:wal
  u8 read_version = 1:journal 2:wal
  u8 reserved_space
  u8 max_payload_fraction
  u8 min_payload_fraction
  u8 leaf_payload_fraction
  u32be change_counter
  u32be pages
  u32be first_freelist_page
  u32be freelist_pages
  u32be schema_cookie
  u32be schema_format
  u32be default_cache_size
  u32be largest_root_page
  u32be text_encoding = 1:utf-8 2:utf-16le 3:utf-16be
  u32be user_version
  u32be incremental_vacuum
  u32be application_id
  pad[20]
  u32be version_valid_for
  u32be sqlite_version
}

# RIFF: a form type and chunks, each padded to an even length. WAV is RIFF
# whose first chunk says how the sound is stored.
struct riff_chunk {
  char[4] id
  u32le size
  bytes[size] data
  pad[1] if size & 1
}
struct riff {
  char[4] magic
  u32le size
  char[4] form
  riff_chunk[*] chunks
}
struct wav {
  char[4] magic
  u32le size
  char[4] form
  char[4] fmt_id
  u32le fmt_size
  u16le format = 1:pcm 3:float 6:alaw 7:mulaw 65534:extensible
  u16le channels
  u32le sample_rate
  u32le byte_rate
  u16le block_align
  u16le bits_per_sample
  bytes[fmt_size - 16] fmt_extra if fmt_size > 16
  pad[1] if fmt_size & 1
  riff_chunk[*] chunks
}

# BMP: the file header and the bitmap header, whose length says which fields it has.
struct bmp {
  char[2] magic
  u32le file_size
  u16le reserved1
  u16le reserved2
  u32le pixel_offset
  u32le header_size = 12:core 40:info 52:v2 56:v3 108:v4 124:v5
  u16le core_width if header_size == 12
  u16le core_height if header_size == 12
  i32le width if header_size > 12
  i32le height if header_size > 12
  u16le planes
  u16le bits_per_pixel
  u32le compression = 0:rgb 1:rle8 2:rle4 3:bitfields 4:jpeg 5:png 6:alphabitfields if header_size > 12
  u32le image_size if header_size > 12
  i32le x_pixels_per_metre if header_size > 12
  i32le y_pixels_per_metre if header_size > 12
  u32le colors_used if header_size > 12
  u32le colors_important if header_size > 12
  u32le red_mask if header_size >= 52
  u32le green_mask if header_size >= 52
  u32le blue_mask if header_size >= 52
  u32le alpha_mask if header_size >= 56
}

# PE (Windows .exe and .dll): the DOS header leads to the PE header, which is
# followed by the optional header and the section table.
struct pe_section {
  char[8] name
  u32le virtual_size
  u32le virtual_address
  u32le raw_size
  u32le raw_offset
  u32le relocations_offset
  u32le line_numbers_offset
  u16le relocations
  u16le line_numbers
  u32le characteristics
}
struct pe_header {
  char[4] signature
  u16le machine = 332:i386 452:arm 34404:x86_64 43620:arm64
  u16le sections
  time32le timestamp
  u32le symbol_table
  u32le symbols
  u16le optional_size
  u16le characteristics
  u16le optional_magic = 267:pe32 523:pe32+ if optional_size > 0
  u8 linker_major if optional_size > 0
  u8 linker_minor if optional_size > 0
  u32le code_size if optional_size > 0
  u32le initialized_data_size if optional_size > 0
  u32le uninitialized_data_size if optional_size > 0
  u32le entry_point if optional_size > 0
  u32le code_base if optional_size > 0
  u32le data_base if optional_magic == 267
  u32le image_base32 if optional_magic == 267
  u64le image_base if optional_magic == 523
  u32le section_alignment if optional_size > 0
  u32le file_alignment if optional_size > 0
  bytes[optional_size - 40] optional_rest if optional_size > 40
  pe_section[sections] section_table
}
struct pe {
  char[2] magic
  bytes[58] dos_header
  u32le pe_offset -> pe_header
}

# tar: the header of the first file. Its numbers are text, in octal.
struct tar {
  char[100] name
  char[8] mode
  char[8] uid
  char[8] gid
  char[12] size
  char[12] mtime
  char[8] checksum
  char[1] type
  char[100] link_name
  char[6] magic
  char[2] version
  char[32] user
  char[32] group
  char[8] device_major
  char[8] device_minor
  char[155] prefix
  pad[12]
}

# Java class: the start of the file. The constant pool that follows has
# entries of several sizes, some of which count twice, and is not read.
struct java_class {
  u32be magic
  u16be minor
  u16be major = 45:1.1 46:1.2 47:1.3 48:1.4 49:5 50:6 51:7 52:8 53:9 54:10 55:11 56:12 57:13 58:14 59:15 60:16 61:17 62:18 63:19 64:20 65:21 66:22 67:23 68:24
  u16be constant_pool_count
}
")

(defun load-builtin-templates ()
  (load-struct-text +builtin-templates+))

(load-builtin-templates)

(defun find-zip-end (rope)
  "Offset of a ZIP file's end-of-central-directory record, or NIL."
  (let* ((size (rope-chars rope))
         (start (max 0 (- size 65557)))
         (tail (rope-substring rope start size))
         (hit (search (bytes-to-chars #(#x50 #x4b 5 6)) tail :from-end t)))
    (and hit (+ start hit))))

(defun pe-header-offset (rope)
  "For a file that begins as a DOS program: the offset of its PE header, or NIL if it has none."
  (when (>= (rope-chars rope) 64)
    (let ((at (bytes-integer (chars-to-bytes (rope-substring rope 60 64)) 0 4 nil)))
      (and (rope-starts-with-p rope (coerce '(#x50 #x45 0 0) '(simple-array (unsigned-byte 8) (*))) at)
           at))))

(defun detect-builtin-format (rope)
  (flet ((starts (&rest bytes)
           (rope-starts-with-p rope (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
         (byte-at (i) (and (< i (rope-chars rope)) (char-byte (rope-char rope i)))))
    (cond ((starts #x7f #x45 #x4c #x46)
           (let ((wide (not (eql (byte-at 4) 1))) (big (eql (byte-at 5) 2)))
             (values (if wide "elf64" "elf32") 0 big
                     (format nil "ELF ~:[32~;64~]-bit ~:[little~;big~]-endian" wide big))))
          ((starts #xcf #xfa #xed #xfe) (values "macho64" 0 nil "Mach-O 64-bit"))
          ((starts #xfe #xed #xfa #xcf) (values "macho64" 0 t "Mach-O 64-bit big-endian"))
          ((starts #xce #xfa #xed #xfe) (values "macho32" 0 nil "Mach-O 32-bit"))
          ((starts #xfe #xed #xfa #xce) (values "macho32" 0 t "Mach-O 32-bit big-endian"))
          ;; Java class files begin the same way, with a version (45 and up)
          ;; where a universal binary has its count of architectures.
          ((and (starts #xca #xfe #xba #xbe) (eql (byte-at 4) 0) (eql (byte-at 5) 0)
                (eql (byte-at 6) 0) (< (or (byte-at 7) 255) 20))
           (values "macho_fat" 0 t "Mach-O universal binary"))
          ((and (starts #xca #xfe #xba #xbe) (byte-at 7))
           (values "java_class" 0 t "Java class file"))
          ((rope-starts-with-p rope (encode-string (format nil "SQLite format 3~C" (code-char 0))))
           (values "sqlite" 0 t "SQLite database"))
          ((and (starts #x52 #x49 #x46 #x46) (rope-starts-with-p rope (encode-string "WAVEfmt ") 8))
           (values "wav" 0 nil "WAV sound (RIFF)"))
          ((starts #x52 #x49 #x46 #x46) (values "riff" 0 nil "RIFF file"))
          ;; Two letters are little to go by: the header's length must be one a bitmap has.
          ((and (starts #x42 #x4d) (member (byte-at 14) '(12 40 52 56 108 124))
                (eql (byte-at 15) 0) (eql (byte-at 16) 0) (eql (byte-at 17) 0))
           (values "bmp" 0 nil "BMP image"))
          ((and (starts #x4d #x5a) (pe-header-offset rope))
           (values "pe" 0 nil "PE executable (Windows)"))
          ((rope-starts-with-p rope (encode-string "ustar") 257)
           (values "tar" 0 nil "tar archive (the first file's header)"))
          ((starts #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a) (values "png" 0 t "PNG image"))
          ((starts #x1f #x8b) (values "gzip" 0 nil "gzip"))
          ((or (starts #x50 #x4b 3 4) (starts #x50 #x4b 5 6))
           (let ((end (find-zip-end rope)))
             (if end
                 (values "zip" end nil "ZIP archive (from the record at its end)")
                 (values "zip_local" 0 nil "ZIP archive (no directory found: the first file)")))))))

(pushnew 'detect-builtin-format *format-detectors*)
