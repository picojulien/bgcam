# bgcam

Webcam virtuelle pour Linux : bgcam lit la webcam, détoure la personne,
floute le fond ou le remplace (image, vidéo en boucle, scène animée), et
publie le résultat sur une caméra virtuelle utilisable dans Meet, Zoom,
Jitsi… Des gestes de la main changent le fond.

Écrit en OCaml 5. Le C assure les appels aux bibliothèques
TFLite et MediaPipe (inférence), V4L2 (capture et sortie),
libjpeg, libwebp, SDL2 (fenêtre de réglage).

## Installation

Testé sur Debian 13 et testing (« forky »). Les noms de paquets ci-dessous
sont ceux de Debian ; ailleurs, chercher les mêmes bibliothèques.

### 1. Dépendances système

```bash
sudo apt install build-essential pkg-config curl unzip ffmpeg \
  libtensorflow-lite-dev libjpeg-dev libwebp-dev \
  libsdl2-dev libsdl2-ttf-dev fonts-dejavu-core \
  v4l2loopback-dkms linux-headers-$(uname -r)
```

- `libtensorflow-lite-dev` : inférence des modèles MediaPipe (TFLite 2.14).
- `ffmpeg` : lecture des fonds vidéo (WebM, MP4…).
- `v4l2loopback-dkms` : la caméra virtuelle. DKMS compile le module pour le
  noyau en cours, d'où les en-têtes `linux-headers-$(uname -r)`. Avec Secure
  Boot, le module doit être signé (DKMS propose d'enrôler une clé MOK à
  l'installation).

### 2. OCaml (5.2 ou plus) et dune

bgcam n'utilise aucune bibliothèque OCaml hors de la distribution standard ;
il suffit du compilateur et de dune. Avec opam :

```bash
sudo apt install opam
opam init                      # une fois
opam switch create bgcam 5.3.0
eval $(opam env --switch=bgcam)
opam install dune yojson ppx_deriving_yojson
```

Dans une copie du dépôt, un switch local suffit :
`opam switch create . 5.3.0 --deps-only` (installe aussi `yojson` et
`ppx_deriving_yojson`, lus dans `bgcam.opam`).

Si la distribution fournit déjà OCaml ≥ 5.2 et dune, ils conviennent.

### 3. Compilation

```bash
git clone git@github.com:picojulien/bgcam.git
cd bgcam
dune build
dune install                   # installe `bgcam` dans le switch opam
```

Sans `dune install`, le programme est `_build/default/src/main.exe`.

### 4. Caméra virtuelle

Créer la caméra (à refaire après chaque redémarrage) :

```bash
sudo modprobe v4l2loopback devices=1 video_nr=10 card_label=bgcam exclusive_caps=1
```

Pour qu'elle existe à chaque démarrage :

```bash
echo v4l2loopback | sudo tee /etc/modules-load.d/v4l2loopback.conf
echo 'options v4l2loopback devices=1 video_nr=10 card_label=bgcam exclusive_caps=1' \
  | sudo tee /etc/modprobe.d/v4l2loopback.conf
```

`exclusive_caps=1` est nécessaire pour que Chrome et Firefox la voient comme
une caméra.

### 5. Ne lire la webcam que si quelqu'un lit la sortie (facultatif)

`bgcam-watch` surveille `/dev/video10` et signale à bgcam, par `SIGUSR1`
(un lecteur est apparu) ou `SIGUSR2` (plus de lecteur depuis 5 s), s'il doit
travailler. Au repos, bgcam libère la vraie webcam (son voyant s'éteint),
arrête la segmentation, les gestes et les clips de fond, et garde la sortie
ouverte pour que l'application voie toujours la caméra ; il rouvre la webcam
dès qu'un lecteur arrive (environ une seconde). Avec `--ui`, la fenêtre reste
ouverte et affiche « EN VEILLE » sur l'aperçu figé ; la fenêtre elle-même n'est
pas un lecteur. Avec `--input`, bgcam ne s'endort jamais (pas de webcam).

```bash
bgcam-watch                    # lance-le à côté de bgcam
bgcam-watch --delay 10         # attendre 10 s sans lecteur avant le repos
bgcam-watch --once             # liste les lecteurs actuels et s'arrête
```

Un lecteur est un autre processus qui a le périphérique ouvert **et** mappé
en mémoire, c'est-à-dire qui capture : un navigateur qui ne fait que lister
les caméras ne compte pas (`--any-open` le compte). bgcam écrit son PID dans
`$XDG_RUNTIME_DIR/bgcam.pid` (`--pidfile` pour un autre chemin) et
`bgcam-watch` renvoie l'état toutes les 5 s, ce qui rattrape un signal perdu
ou un bgcam relancé. `contrib/bgcam-watch.service` est un service
utilisateur systemd. Sans `bgcam-watch`, bgcam travaille en permanence.

### 6. Économiser le processeur quand l'image ne bouge pas (facultatif)

`--skip-seg SEUIL` : si l'image a peu bougé depuis la dernière segmentation
(écart moyen de vert, 0..255, sur la cellule la plus agitée d'une grille 16x9),
bgcam réutilise le masque précédent (la composition utilise toujours l'image
fraîche) et ne relance pas le détecteur de mains quand aucune main n'est vue.
Une resegmentation est forcée chaque seconde. Le bruit du capteur dépend de la
lumière : environ 2 avec l'objectif caché, 4,5 à 6 dans une pièce sombre
(C920, scène fixe). Prendre un seuil au-dessus (par exemple `--skip-seg 8`).
`--debug-motion` journalise le mouvement mesuré et le nombre de sauts.

### 5. Configuration

```bash
mkdir -p ~/.config/bgcam
cp config.toml ~/.config/bgcam/
```

Le fichier est commenté ; les fonds (`[backgrounds]`) et les gestes
(`[gestures.map]`) s'y déclarent. Sans fichier, bgcam floute le fond.

### 6. Premier essai

Sans webcam ni caméra virtuelle, sur une photo :

```bash
bgcam --input photo.jpg --no-output --frames 60 --snapshot sortie.jpg
```

Le premier lancement télécharge les modèles MediaPipe (environ 9 Mo) dans
`~/.cache/bgcam`.

Puis pour de vrai, avec la fenêtre de réglage :

```bash
bgcam --ui
```

Dans Meet, choisir la caméra **bgcam**. Pour voir la sortie sans appel :
`ffplay /dev/video10`.

### Dépannage

| Symptôme | Cause et solution |
|---|---|
| `webcam déjà utilisée par une autre application` | Une seule application peut lire la webcam : fermer l'onglet ou l'application qui l'utilise (`fuser -v /dev/video0` la nomme). Les autres doivent passer par la caméra « bgcam ». |
| `/dev/video10 n'existe pas` | Charger le module (étape 4). |
| « bgcam » absente de la liste des caméras du navigateur | PipeWire a recensé la caméra virtuelle avant que bgcam n'écrive dedans et l'a prise pour une sortie. Lancer bgcam avant le navigateur, ou `systemctl --user restart wireplumber`, puis recharger la page. |
| `Permission denied` sur `/dev/video*` | Ajouter l'utilisateur au groupe `video` (`sudo usermod -aG video $USER`, puis se reconnecter). |
| Image saccadée (15 i/s au lieu de 30) | Souvent la webcam qui ralentit en faible lumière : éclairer davantage. |
| `modprobe: FATAL: Module v4l2loopback not found` | Le module n'est pas compilé pour ce noyau : réinstaller `linux-headers-$(uname -r)` puis `sudo dpkg-reconfigure v4l2loopback-dkms`. |

## Utilisation

```
bgcam [--config FICHIER] [--bg NOM] [--camera DEV | --input FICHIER] [--ui] [--debug-gestures]
```

- `--bg NOM` : fond de départ (`blur`, `none`, un nom de `[backgrounds]`, ou
  directement un chemin : image, vidéo ou dossier de scène, par exemple
  `--bg ~/Videos/plage.webm`).
- `--ui` : fenêtre de réglage (voir plus bas).
- `--debug-gestures` : journalise ce que voit la reconnaissance de gestes.
- `--record NOM` : enregistre un geste personnel (voir plus bas).
- `--camera DEV` : webcam à lire (défaut : `/dev/video0`, ou `[camera] device`).
- `--input FICHIER` : traite une vidéo (lue en boucle) ou une image JPEG à la
  place de la webcam.
- `--flip SENS` : retourne le fond (image, vidéo, scène), pas la personne :
  `horizontal` (miroir), `vertical` (haut/bas) ou `both`. En config : `flip`
  dans `[background]`.
- `--no-output`, `--frames N`, `--snapshot JPEG` : essais.

Ctrl-C arrête bgcam proprement.

## Avatars animés

```bash
bgcam --santa --bg examples/plage --ui
```

Le bouton d’avatar alterne entre la caméra, le squelette et le Père Noël.
Pour retrouver le choix au démarrage, enregistrez les réglages ou indiquez
`avatar = "santa"` dans `[background]`. Les options `--santa` et
`--skeleton` choisissent l’avatar au lancement.

Avec un avatar, la caméra sert uniquement au suivi local et aux gestes.
L’aperçu, les captures et la sortie virtuelle affichent le décor et un
personnage articulé. Si la personne sort du champ, seul le décor reste.
Le suivi de la pose est libéré quand on désactive l’avatar. Lorsque
l’avatar reste sélectionné sans personne à l’écran, le détourage vérifie
le retour quatre fois par seconde et relance le suivi détaillé.
Un fond uni remplace les modes flou et brut, ainsi que l’attente de
la première image d’un clip. Désactiver le bouton rétablit le rendu
habituel, y compris la caméra brute si `none` est sélectionné.

Le suivi concerne une personne. Le crâne suit les yeux et la mâchoire
quand le visage est assez grand. De loin, la pose donne une estimation de
l’orientation de la tête. Les phalanges sont dessinées quand les mains
sont suivies. Les gestes de commande et les transitions automatiques
restent actifs. La téléportation de la silhouette est suspendue.

Le premier lancement du mode télécharge le modèle Holistic et extrait
la bibliothèque C de la distribution MediaPipe 1.2.3 pour Linux x86-64.
Il faut `curl`, `unzip`, `sha256sum`, `libegl1` et `libgles2`. Les fichiers
sont vérifiés par SHA-256 et conservés dans `~/.cache/bgcam` (ou
`$XDG_CACHE_HOME/bgcam`). Python n’est pas requis. Compter environ
140 Mio sur disque. Le test `contrib/test-skeleton.sh` compare les
sorties avec deux entrées synthétiques, sans ouvrir de webcam.

### Modèles dans un dossier

Les exemples `examples/avatars/pere-noel` et `examples/avatars/squelette`
utilisent des pièces photoréalistes en PNG transparent.

```bash
bgcam --avatar examples/avatars/pere-noel --bg noel --ui
```

L’exemple `examples/avatars/squelette-dessin` utilise seulement des traits
et des formes déclarés dans `avatar.json`. Essayez-le avec
`bgcam --avatar examples/avatars/squelette-dessin --bg examples/plage --ui`.

Pour choisir ces modèles dans l’interface, déclarez leurs dossiers dans
`config.toml`. Le bouton d’avatar parcourt aussi les modèles déclarés.

```toml
[background]
avatar = "pere-noel"

[avatars]
pere-noel = "~/tools/bgcam/examples/avatars/pere-noel"
squelette-photo = "~/tools/bgcam/examples/avatars/squelette"
squelette-dessin = "~/tools/bgcam/examples/avatars/squelette-dessin"
```

Chaque dossier contient un `avatar.json` et ses pièces. Modifiez le JSON ou
remplacez un PNG pour voir le résultat à chaud. En cas d’erreur, bgcam garde
le dernier modèle valide. Les deux modèles suivent l’orientation de
la tête. Le Père Noël anime aussi le regard, les paupières et la bouche
quand ces points sont visibles. La mandibule du squelette s’ouvre avec la bouche.

Le JSON contient une liste ordonnée de `layers`. Chaque calque définit
`from` et `toward` comme deux listes d’indices. Leur moyenne définit
l’origine et la direction du repère. Les indices vont de 0 à 32 pour le
corps, de 33 à 53 pour la main gauche, de 54 à 74 pour la main droite et
de 75 à 552 pour le visage. Un calque est masqué si l’un de ses points
manque. `unless_visible` permet de définir un calque de secours, visible
tant que les points indiqués ne sont pas tous suivis.

Un `sprite` place un PNG local dans le rectangle `a`–`b`, exprimé en
longueurs du segment. Utilisez `vertical: true` lorsque le haut de
l’image doit pointer vers l’origine du segment et `mirror: true` pour
retourner l’image. Un calque peut aussi dessiner des `strokes` avec
`a`, `b`, `radius` et une couleur hexadécimale comme `"c5b495"`.
Pour une photo de visage, le champ `face` d’un sprite indique `eyes`
(deux centres, de gauche à droite dans l’image) et `mouth` (centre de
la bouche). Ces positions vont de 0 à 1 sur le PNG. Sur un sprite séparé
de mandibule, `jaw_travel` donne sa course maximale, en proportion de
la hauteur du sprite.

## Fonds

Déclarés dans `[backgrounds]` de la configuration :

- image JPEG ou WebP, WebP animé ;
- vidéo (WebM, MP4, MKV, MOV, GIF), lue en boucle par ffmpeg ;
- **scène** : un dossier décrit par un fichier `scene.json`, une petite
  machine à états :

```
vaisseau/
  scene.json
  etoiles.png              état (image fixe)
  nebuleuse.webm           état (clip joué en boucle)
  etoiles-nebuleuse.webm   clip de la transition etoiles -> nebuleuse
  nebuleuse-etoiles.webm   clip de la transition retour
  masque.jpg               facultatif, voir plus bas
```

```json
{
  "start": "etoiles",
  "states": [
    { "name": "etoiles", "file": "etoiles.png" },
    { "name": "nebuleuse", "file": "nebuleuse.webm" }
  ],
  "transitions": [
    { "from": "etoiles", "to": "nebuleuse",
      "steps": [
        { "file": "etoiles-nebuleuse.webm", "start": 5.0, "stop": 6.0 },
        { "file": "flash.png", "stop": 0.4 },
        { "file": "etoiles-nebuleuse.webm", "start": 9.0 }
      ] }
  ]
}
```

Un **état** est une image fixe (PNG, JPEG, WebP, décodée une fois : sans
perte, sans raccord de boucle, sans décodage vidéo tant que rien ne bouge)
ou un clip joué en boucle. Les états se suivent dans l'ordre du fichier ;
`start` (facultatif) désigne celui du départ.

Une **transition** est une suite d'**étapes** jouées une fois, puis la
scène arrive à l'état `to`, rejoué depuis son début. Une étape est un
segment de film (`file`, `start` en secondes, 0 par défaut, `stop`, jusqu'à
la fin par défaut) ou une image affichée `stop` - `start` secondes. Sans
transition entre deux états, on passe de l'un à l'autre par un fondu.

`on_absent` et `on_present` (facultatifs, noms d'états) font rejoindre à la
scène, par sa transition, un état quand la personne quitte le champ (après
`absent_delay`) et un autre à son retour. La scène gère alors seule
l'absence : le fond n'est plus tamisé. `examples/plage/` en est un exemple
complet, avec des images seulement : plage de jour (`jour`), de nuit (`nuit`),
crépuscule comme étape de transition, et main à plat pour sélectionner
la plage. Le fichier `config.toml` associe le poing au flou et le V à l'image brute
(`bgcam --config examples/plage/config.toml --ui`). Pour des transitions
animées, remplacer l'étape image par un clip (`"file": "jour-nuit.webm"`).

Sans `scene.json`, la scène est déduite des noms de fichiers : les clips
sans tiret sont des états (ordre alphabétique) et `a-b` est la transition
de `a` vers `b`. À nom égal, une image l'emporte sur une vidéo.

Le fichier `scene.json` de la plage contient les réglages suivants au
même niveau que `start`.

```json
{
  "gesture": "Open_Palm",
  "gesture_options": { "advance": false, "min_score": 0.60, "hold": 0.18, "grace": 0.16 }
}
```

Quand la plage est sélectionnée, la main ouverte la rappelle depuis le flou
ou la vue brute. Avec `advance` à `false`, répéter
le geste laisse la scène telle quelle. Les transitions automatiques
d’absence et de retour restent actives. Par défaut, `advance` vaut `true`
et répéter le geste fait avancer la scène.

Les options locales remplacent les réglages globaux de confiance
(`min_score`) et de maintien (`hold`, en secondes) pour ce geste.
`grace` indique combien de secondes de détection manquée on tolère
pendant le maintien (0 par défaut). Le déclenchement exige une détection
positive. Par exemple, `"gesture_options": {"hold": 0.5}` fixe le maintien
à 500 ms pour le geste de la scène.

Choisissez une scène dans l’interface, avec `--bg` ou comme fond par
défaut. Seul le geste de ce dossier est alors actif, y compris après un
passage au flou ou à la vue brute. Par exemple, `engage` fait avancer Noël
mais reste sans effet sur la plage. La main ouverte ne quitte pas Noël.
Si bgcam démarre sur le flou sans scène sélectionnée, seuls les gestes
globaux de `[gestures.map]` sont disponibles. Ces associations explicites
restent prioritaires. Un clic sur la scène déjà active dans l’interface
demande toujours le passage à l’état suivant.

bgcam relit le `scene.json` du dossier sélectionné toutes les 500 ms.
Les réglages du geste et de la téléportation changent en cours de lecture. Si les états ou
transitions changent, bgcam attend la fin de la transition en cours et
conserve l’état atteint si son nom existe toujours. En cas d’erreur de
lecture du JSON, la dernière configuration valide reste active. Les
autres dossiers sont relus à leur prochaine sélection.

Un fondu de 0,6 s masque le raccord quand une
boucle est interrompue. Un fichier `masque.jpg` facultatif dans le dossier
indique en blanc les zones à ne pas tamiser en l'absence de personne (une
fenêtre sur l'extérieur, par exemple). Les clips ne sont pas fournis : n'importe quelles
vidéos dont les fins et débuts se raccordent conviennent.

Sans geste, `blur` (flou) et `none` (image brute) sont toujours disponibles.

`brightness` (section `[background]`) règle la luminosité du fond derrière
la personne, sans toucher à la personne. Quand personne n'est détecté devant la caméra pendant `absent_delay`
secondes, le fond (image, vidéo ou scène) baisse jusqu'à
`absent_brightness`, puis revient dès le retour. Au retour, la personne reste
cachée `teleport_delay` secondes (2 par défaut, le temps que la lumière
remonte) puis se matérialise de bas en haut en `teleport_time` secondes (1,6),
dans un scintillement de particules dorées, comme une téléportation de
Star Trek. `teleport_delay = -1` supprime l'effet.

Chaque dossier peut redéfinir `teleport_delay` et `teleport_time` en
secondes dans `scene.json`, au même niveau que `start`. Chaque clé omise
reprend sa valeur dans `[background]`. La plage utilise
`"teleport_delay": -1.0` pour afficher immédiatement la personne à son
retour pendant que la scène passe de la nuit au jour. Un délai de
`0.0` lance la matérialisation sans attente.

`match_light` (0 à 1, défaut 0,5) rapproche la luminosité de la personne de
celle du fond visible autour d'elle, et très légèrement sa teinte, pour
qu'elle semble éclairée par la scène. Le gain est borné (de 0,6 à 1,25 pour
la luminosité, ±10 % pour la teinte) et lissé sur une seconde environ. Pas
d'effet avec le flou ni l'image brute.

## Gestes

Gestes prédéfinis : `Open_Palm`, `Closed_Fist`, `Victory`, `Thumb_Up`,
`Thumb_Down`, `Pointing_Up`, `ILoveYou`. Dans `[gestures.map]`, chaque geste
reçoit une action : `blur`, `none`, `next`, `prev` ou un nom de fond.

Un geste déclenche après avoir été tenu `hold` secondes, une seule fois : il
doit disparaître 0,8 s avant de pouvoir redéclencher.

### Gestes personnels

Une pose de la main s'apprend en quelques secondes (bgcam ne doit pas déjà
tourner, il tient la webcam) :

```bash
bgcam --record pouce_index        # 100 exemples ; --samples N pour changer
```

Après 3 s, bgcam enregistre la main visible. Varier un peu la pose pendant
ce temps (inclinaison, distance, main gauche et droite), dans la lumière où
le geste servira. Relancer la même commande ajoute des exemples. Associer
ensuite le geste à une action : `pouce_index = "next"` dans
`[gestures.map]`.

Les exemples sont dans `~/.config/bgcam/gestures/NOM.txt` ; supprimer le
fichier oublie le geste. Un geste personnel est reconnu quand la main est
assez proche de ses exemples (`max_distance`, distance affichée par `--ui` et
`--debug-gestures`) ; un geste prédéfini reconnu avec assurance garde la
priorité s'il diffère de ce que le classifieur voit dans les exemples. Seules
les poses statiques d'une main sont reconnues, pas les mouvements. Choisir
une pose qui ne ressemble pas à la main au repos.

## Fenêtre de réglage

`bgcam --ui` ouvre une fenêtre avec l'aperçu de la sortie, ce que voit la
reconnaissance de gestes, des boutons pour choisir le fond (« État suivant » passe
à l'état suivant d'une scène) et des curseurs pour les seuils du détourage,
la force du flou et les réglages des gestes. Les changements s'appliquent
tout de suite ; « Enregistrer les réglages » les écrit dans le fichier de
configuration en gardant ses commentaires. La fenêtre se redimensionne (au minimum 1000×800) :
l'aperçu grandit avec elle. Fermer la fenêtre laisse bgcam
tourner. Les boutons « Fond miroir ↔ » et « Fond haut/bas ↕ » retournent le
fond, sans toucher à la personne.

## Organisation du code

- `src/skeleton.ml` et `src/holistic_stubs.c` assurent le suivi et le dessin du squelette.

- `src/main.ml` : fonds, scènes, déclenchement des gestes, boucle principale.
- `watch/bgcam_watch.ml` : surveillance des lecteurs de la webcam virtuelle (`bgcam-watch`).
- `src/scene_conf.ml` : format de `scene.json` (records décodés par `ppx_deriving_yojson`).
- `src/img.ml` : images, flou, composition (parallélisée sur 4 domaines).
- `src/seg.ml` : détourage (modèle selfie_segmenter, hystérésis contre le
  clignotement).
- `src/hands.ml` : gestes ; réimplémente la chaîne MediaPipe (paume, zone de
  la main, 21 points, plongement, classifieur).
- `src/custom.ml` : gestes personnels (plus proches voisins).
- `src/live.ml`, `src/ui.ml`, `src/ui_stubs.c` : réglages en direct et
  fenêtre de réglage.
- `src/config.ml` : lecture et écriture de la configuration.
- `src/models.ml` : téléchargement des modèles.
- `src/stubs.c` : liaisons C, dont l'opération TFLite
  `Convolution2DTransposeBias` que la bibliothèque Debian ne fournit pas.
- `proto/` : premier prototype Python (MediaPipe officiel), gardé comme
  référence de comparaison.
