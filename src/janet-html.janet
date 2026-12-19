(def escape
  (let [escaper (peg/compile ~(% (any (+ (<- (some (if-not (set `&<>"'/%`) 1)))
                                         (/ (<- 1) {"&" "&amp;" "<" "&lt;" ">" "&gt;" `"` "&quot;"
                                                    "'" "&#x27;" "/" "&#x2F;" "%" "&#37;"})))))]
    (fn escape [str]
      ((peg/match escaper (if (bytes? str) str (string str))) 0))))


(defn raw [val]
  [:text val])


(defn doctype [version &opt style]
  (let [key [version (or style "")]
        doctypes {[:html5 ""] (raw "<!DOCTYPE HTML>")
                  [:html4 :strict] (raw `<!DOCTYPE HTML PUBLIC "-//W3C//DTD HTML 4.01//EN" "http://www.w3.org/TR/html4/strict.dtd">`)
                  [:html4 :transitional] (raw `<!DOCTYPE HTML PUBLIC "-//W3C//DTD HTML 4.01 Transitional//EN" "http://www.w3.org/TR/html4/loose.dtd">`)
                  [:html4 :frameset] (raw `<!DOCTYPE HTML PUBLIC "-//W3C//DTD HTML 4.01 Frameset//EN" "http://www.w3.org/TR/html4/frameset.dtd">`)
                  [:xhtml1.0 :strict] (raw `<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN" "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd">`)
                  [:xhtml1.0 :transitional] (raw `<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Transitional//EN" "http://www.w3.org/TR/xhtml1/DTD/xhtml1-transitional.dtd">`)
                  [:xhtml1.0 :frameset] (raw `<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Frameset//EN" "http://www.w3.org/TR/xhtml1/DTD/xhtml1-frameset.dtd">`)
                  [:xhtml1.1 ""] (raw `<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.1//EN" "http://www.w3.org/TR/xhtml11/DTD/xhtml11.dtd">`)
                  [:xhtml1.1 :basic] (raw `<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML Basic 1.1//EN" "http://www.w3.org/TR/xhtml-basic/xhtml-basic11.dtd">`)}]
    (get doctypes key "")))


(def- void-elements
  {:area true :base true :br true :col true :embed true
   :hr true :img true :input true :keygen true :link true
   :meta true :param true :source true :track true :wbr true})


(defn- void-element?
  [name]
  (void-elements name))


(defn- text-element?
  [name]
  (= name :text))


(defn- push-string
  [buf x]
  (buffer/push buf (if (bytes? x) x (string x))))


(def- parsed-tags @{})

(defn- parse-tag
  ``Split tag eg `:div.a.b` into name and classes``
  [name]
  (or (parsed-tags name)
      (let [parts (string/split "." name)
            parsed [(first parts) (drop 1 parts)]]
        (put parsed-tags name parsed)
        parsed)))


(defn- element-name [name]
  (first (parse-tag name)))


(defn- render-opening-tag [buf name attrs]
  (let [dot-classes ((parse-tag name) 1)
        string-classes (let [class (get attrs :class)]
                         (case (type class)
                           :string (string/split " " class)
                           :tuple class
                           :array class
                           []))
        classes (if (and (empty? dot-classes) (empty? string-classes))
                  ""
                  (string/trim (string/join [;dot-classes ;string-classes] " ")))

        attrs (if (empty? classes)
                attrs
                (merge attrs {:class classes}))]

    (buffer/push buf "<" (element-name name))
    (eachp [attr value] attrs
      (buffer/push buf " ")
      (push-string buf attr)
      (buffer/push buf `="`)
      (push-string buf value)
      (buffer/push buf `"`))
    (buffer/push buf (if (void-element? name) " />" ">"))))


(defn- first-child
  [children]
  (if (indexed? children)
    (when (not (empty? children))
      (first children))
    children))


(defn- valid-children?
  [children]
  (or (indexed? children)
      (number? children)
      (string? children)
      (buffer? children)
      (nil? children)))


(defn- render-children
  [render buf children]
  (let [child (first-child children)]
    (cond
      (indexed? child) (each c children (render buf c))
      (keyword? child) (render buf children)
      (all valid-children? children) (each c children
                                       (if (indexed? c) (render buf c) (buffer/push buf (escape c))))
      (nil? child) buf
      (empty? child) buf
      :else (push-string buf children))))


(defn- validate-element
  [name attrs children]
  (unless (keyword? name)
    (error "tag name must be a keyword, such as :a, :div or :h3"))
  (unless (dictionary? attrs)
    (error "tag attributes must be a dictionary, such as {:class \"code\" }"))
  (unless (valid-children? children)
    (error "tag children must be a string, number, array, or tuple")))


(defn- render-element
  [render buf name attrs children]
  (validate-element name attrs children)
  (cond
    (void-element? name) (render-opening-tag buf name attrs)
    (text-element? name) (push-string buf (first children))
    :else (do
            (render-opening-tag buf name attrs)
            (render-children render buf children)
            (buffer/push buf "</" (element-name name) ">"))))


(defn- render
  [buf element]
  (cond
    (nil? element) buf
    (not (indexed? element)) (buffer/push buf (escape element))
    # Use :<> as the element "name" to return multiple html elements without
    # having to wrap them in a useless extra html element.
    (= :<> (first element)) (each e (drop 1 element) (render buf e))
    (all valid-children? element) (each e element (render buf e))
    :else (let [[name attrs] element]
            (if (dictionary? attrs)
              (render-element render buf name attrs (filter truthy? (drop 2 element)))
              (render-element render buf name {} (filter truthy? (drop 1 element)))))))


(defn encode [& args]
  (let [buf @""]
    (each arg args (render buf arg))
    (string buf)))

(def html encode)
