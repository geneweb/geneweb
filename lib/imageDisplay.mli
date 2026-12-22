open Config

val print_image_file : config -> string -> (unit, string) result
(** [print_image_file conf fname] sends an HTTP response with the content of the
    file at path [fname]. The MIME type is deduced from the [fname] extension.
    Returns [Error msg] if the extension is not supported or the file cannot be
    read. *)

val print_source : config -> Geneweb_db.Driver.base -> string -> unit
(** Display an image of given filename in images folder Filename may contain
    sub-folders, but cannot point outside images. A file of the directory of a
    person ([first_name.occ.surname], see [Image.key_dir_basename]) is refused
    to a visitor who may not see the images of that person
    ([Image.has_access_to_carrousel]), as a private file is. A directory named
    as a person who is not in the base is refused to visitors, any other
    directory is not checked. *)

val has_access_to_source : config -> Geneweb_db.Driver.base -> string -> bool
(** [has_access_to_source conf base f] tells if the text [f] of the sources
    folder may be shown: the ones of its [images] sub-folder, such as the
    captions of the images of a person, follow the rules of [print_source]. *)

val print : config -> Geneweb_db.Driver.base -> unit
(** Searches image's filename in the environement [conf.env] and sends HTTP
    response with its content on the socket. If filename isn't presented, looks
    up personal image (portrait) for person mentionned in [conf.env] *)

val print_blason : config -> Geneweb_db.Driver.base -> unit
(** Searches blason filename in the environement [conf.env] and sends HTTP
    response with its content on the socket. If filename isn't presented, looks
    up family image (blason) for person mentionned in [conf.env] *)

val print_html : config -> unit
(** Sends HTTP response with HTML page containg just image specified in
    arguments. *)

val print_folder_images_json : config -> string option -> unit
(** [print_folder_images_json conf folder] sends a JSON array of image paths
    found in [albums_d/folder], as `albums/folder/file.jpg`… Only regular files
    whose extension is in [Image.ext_list_1] are included, sorted
    alphabetically. [folder] may hold several levels separated by [/]. If it is
    [None] or refused by [Image.safe_subpath], an empty array is returned.
    Response [Content-type: application/json]. *)

val print_album_image : config -> unit
(** [print_album_image conf] serves the album image whose path is given by the
    [s] environment parameter, resolved under {!Layout.albums}. The path may
    include subdirectories (e.g. `vacances/foo.jpg`). Paths containing “..” or
    “\\” components are rejected. Access is granted to wizards, friends, or for
    non-private images. *)
