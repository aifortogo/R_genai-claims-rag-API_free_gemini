# Corpus 100 % synthétique, écrit à la main : clauses des conditions générales et gabarits de déclarations.
# Lu par R/gen_data.R ; modifier ce fichier puis relancer gen_data.R régénère toutes les données.
# Les marqueurs {ct} (n° de contrat), {a} (montant) et {n} (jours) sont remplacés à la génération.

CLAUSES <- list(
  list(id = "HAB-INC-C", produit = "HAB", garantie = "incendie", type = "couverture",
       titre = "Incendie, explosion et foudre : événements couverts",
       texte = "Sont garantis les dommages matériels causés au bâtiment et au contenu par l'incendie, l'explosion, l'implosion, la foudre et la chute d'appareils de navigation aérienne, ainsi que les frais d'extinction, de déblai et de relogement temporaire lorsque l'habitation devient inhabitable. Les dégâts de fumée et d'eau d'extinction consécutifs au sinistre sont inclus."),
  list(id = "HAB-INC-X", produit = "HAB", garantie = "incendie", type = "exclusion",
       titre = "Incendie : exclusions",
       texte = "Ne sont pas garantis : l'incendie provoqué intentionnellement par l'assuré ou avec sa complicité, les brûlures causées par une cigarette, un fer à repasser ou tout objet chauffant sans embrasement du bien, ainsi que les dommages subis par un appareil électrique du fait de sa seule surchauffe ou de son défaut interne lorsqu'aucun feu ne s'est propagé."),
  list(id = "HAB-EAU-C", produit = "HAB", garantie = "degats_des_eaux", type = "couverture",
       titre = "Dégâts des eaux : événements couverts",
       texte = "Sont garantis les dommages causés par l'écoulement accidentel et soudain d'eau provenant de canalisations, de conduites, d'appareils sanitaires, de chauffage ou d'appareils électroménagers, notamment en cas de rupture, de gel ou de débordement. Sont également couverts les frais de recherche de fuite et de remise en état des éléments endommagés."),
  list(id = "HAB-EAU-X", produit = "HAB", garantie = "degats_des_eaux", type = "exclusion",
       titre = "Dégâts des eaux : exclusions liées à l'usure et à l'entretien",
       texte = "Ne sont pas garantis les dommages résultant d'une fuite lente ou répétée, d'infiltrations progressives, de l'humidité, de la condensation, de moisissures ou de la corrosion, ni ceux dus à l'usure normale ou au défaut d'entretien des installations (joints, robinetterie, siphons). La réparation de l'installation défectueuse elle-même reste à la charge de l'assuré."),
  list(id = "HAB-EAU-X2", produit = "HAB", garantie = "degats_des_eaux", type = "exclusion",
       titre = "Dégâts des eaux : infiltrations par toiture, façade et nappe phréatique",
       texte = "Sont exclus les dommages causés par des infiltrations à travers la toiture ou les façades lorsqu'elles résultent d'un défaut d'entretien (tuiles manquantes, gouttières obstruées), ainsi que ceux causés par la remontée de la nappe phréatique ou des égouts en dehors de tout événement naturel reconnu."),
  list(id = "HAB-CAT-C", produit = "HAB", garantie = "calamites_naturelles", type = "conditionnelle",
       titre = "Calamités naturelles",
       texte = "Les dommages causés par une inondation par débordement de cours d'eau ou ruissellement, un tremblement de terre, un glissement ou affaissement de terrain sont garantis à condition que l'événement soit officiellement reconnu comme calamité naturelle par les autorités compétentes. L'indemnisation intervient après cette reconnaissance et dans les limites de la législation applicable."),
  list(id = "HAB-VOL-C", produit = "HAB", garantie = "vol", type = "couverture",
       titre = "Vol et vandalisme : événements couverts",
       texte = "Sont garantis le vol et la tentative de vol du contenu de l'habitation, ainsi que les dégradations commises à cette occasion, lorsque les voleurs se sont introduits par effraction, escalade, fausses clés ou par violence sur les personnes. Les frais de remplacement des serrures forcées sont inclus."),
  list(id = "HAB-VOL-X", produit = "HAB", garantie = "vol", type = "exclusion",
       titre = "Vol : exclusions",
       texte = "Ne sont pas garantis le vol commis sans effraction, escalade ni fausses clés, notamment lorsque la porte ou une fenêtre n'était pas verrouillée, le vol commis par une personne vivant au foyer ou avec sa complicité, ainsi que le vol d'objets laissés à l'extérieur du bâtiment, dans le jardin ou sur la terrasse."),
  list(id = "HAB-VOL-P", produit = "HAB", garantie = "vol", type = "procedure",
       titre = "Vol : formalités obligatoires",
       texte = "En cas de vol, l'assuré doit déposer plainte auprès de la police dans les 24 heures et fournir un procès-verbal ainsi qu'une liste détaillée des objets volés accompagnée de preuves de propriété (factures, photos). À défaut de ces justificatifs, l'indemnisation est suspendue jusqu'à complément du dossier."),
  list(id = "HAB-VAL-L", produit = "HAB", garantie = "objets_de_valeur", type = "plafond",
       titre = "Objets de valeur : bijoux, œuvres d'art et collections",
       texte = "Les bijoux, montres de valeur, œuvres d'art, argenterie et collections sont garantis jusqu'à un plafond de 10 % du capital contenu, avec un maximum de 7 500 euros par sinistre, sauf déclaration préalable de ces objets avec estimation d'un expert. Au-delà de ce plafond, aucune indemnité n'est due."),
  list(id = "HAB-TEM-C", produit = "HAB", garantie = "tempete", type = "couverture",
       titre = "Tempête, grêle et poids de la neige : événements couverts",
       texte = "Sont garantis les dommages causés au bâtiment et au contenu par la tempête (vent d'au moins 80 km/h constaté par une station météorologique proche ou par la destruction de bâtiments voisins), la grêle, le poids de la neige ou de la glace, et la chute d'arbres ou de branches sur la toiture, les vérandas et les murs."),
  list(id = "HAB-TEM-X", produit = "HAB", garantie = "tempete", type = "exclusion",
       titre = "Tempête : biens exclus",
       texte = "Sont exclus les clôtures, haies, serres, abris de jardin non ancrés ou démontables, bâches, parasols, trampolines et mobilier de jardin, ainsi que les bâtiments en mauvais état ou délabrés lorsque le dommage est lié à leur vétusté."),
  list(id = "HAB-GLA-C", produit = "HAB", garantie = "bris_de_glace", type = "couverture",
       titre = "Bris de glace",
       texte = "Sont garantis le bris accidentel ou la fêlure des vitres des fenêtres et portes, des baies vitrées, des vérandas, des miroirs et glaces fixés ainsi que des plaques vitrocéramiques, quelle qu'en soit la cause (choc, jeu d'enfants, choc thermique). Les frais de pose et de transport sont inclus."),
  list(id = "HAB-GLA-X", produit = "HAB", garantie = "bris_de_glace", type = "exclusion",
       titre = "Bris de glace : exclusions",
       texte = "Sont exclues les rayures, ébréchures et dégradations superficielles, les vitres déjà fêlées ou endommagées avant la prise d'effet du contrat, les bris survenus lors de travaux de rénovation, de pose ou de déménagement, ainsi que les vitres et glaces mobiles (tables, étagères, objets décoratifs)."),
  list(id = "HAB-RC-C", produit = "HAB", garantie = "rc_familiale", type = "couverture",
       titre = "Responsabilité civile familiale",
       texte = "L'assureur garantit les conséquences pécuniaires de la responsabilité civile de l'assuré, de sa famille vivant au foyer et de ses animaux domestiques lorsqu'un dommage corporel ou matériel est causé à un tiers de manière involontaire (enfant, chien, chute d'un objet, fuite d'eau chez les voisins). La défense en justice est incluse."),
  list(id = "HAB-RC-X", produit = "HAB", garantie = "rc_familiale", type = "exclusion",
       titre = "Responsabilité civile : exclusions",
       texte = "Sont exclus les dommages causés intentionnellement, les dommages subis par les personnes vivant au foyer ou par les parents de l'assuré, les dommages causés par un véhicule à moteur, ceux liés à l'exercice d'une activité professionnelle, ainsi que les amendes."),
  list(id = "HAB-FRA", produit = "HAB", garantie = "franchise", type = "franchise",
       titre = "Franchise habitation",
       texte = "Une franchise de 250 euros est appliquée à chaque sinistre habitation, sauf pour les dégâts des eaux de moins de 2 500 euros (franchise de 125 euros) et pour la responsabilité civile (aucune franchise)."),
  list(id = "HAB-DEC", produit = "HAB", garantie = "declaration", type = "procedure",
       titre = "Déclaration du sinistre habitation",
       texte = "Tout sinistre doit être déclaré à l'assureur dans un délai de 8 jours à compter de sa connaissance. Une déclaration tardive peut réduire l'indemnité à concurrence du préjudice subi par l'assureur. L'assuré prend toutes les mesures utiles pour limiter les dégâts et conserve les biens endommagés."),
  list(id = "HAB-PLA", produit = "HAB", garantie = "plafonds", type = "plafond",
       titre = "Plafonds généraux d'indemnisation habitation",
       texte = "L'indemnisation du bâtiment est plafonnée à la valeur de reconstruction indiquée aux conditions particulières. Le contenu est garanti à concurrence du capital mobilier souscrit. Les frais de relogement sont limités à 12 mois."),
  list(id = "AUTO-RC-C", produit = "AUTO", garantie = "rc_auto", type = "couverture",
       titre = "Responsabilité civile automobile : garantie obligatoire",
       texte = "L'assureur garantit la responsabilité civile du conducteur, du propriétaire et des passagers du véhicule assuré pour les dommages corporels et matériels causés aux tiers lors d'un accident de la circulation, y compris les collisions avec un autre véhicule, un piéton ou un cycliste, conformément à la loi."),
  list(id = "AUTO-RC-X", produit = "AUTO", garantie = "rc_auto", type = "exclusion",
       titre = "Responsabilité civile automobile : droit de recours",
       texte = "L'assureur indemnise les tiers mais se réserve un droit de recours contre l'assuré si le conducteur roulait sous l'influence de l'alcool (plus de 0,5 g/l), de stupéfiants ou de médicaments déconseillés, sans permis valable ou en cas de délit de fuite. Dans ces cas, les dommages propres à l'assuré ne sont pas garantis."),
  list(id = "AUTO-COL-C", produit = "AUTO", garantie = "collision", type = "couverture",
       titre = "Omnium : dommages au véhicule assuré (collision)",
       texte = "La garantie omnium couvre les dommages matériels subis par le véhicule assuré à la suite d'une collision avec un obstacle ou un autre véhicule, d'une sortie de route, d'un renversement ou d'un choc avec un animal, quelle que soit la responsabilité du conducteur, sous déduction de la franchise."),
  list(id = "AUTO-COL-X", produit = "AUTO", garantie = "collision", type = "exclusion",
       titre = "Omnium : exclusions",
       texte = "Sont exclus les dommages dus à l'usure, à une panne mécanique ou électrique, à un défaut d'entretien, les pneus endommagés seuls, ainsi que les dommages survenus lors de courses, rallyes ou compétitions, ou d'essais sur circuit."),
  list(id = "AUTO-VOL-C", produit = "AUTO", garantie = "vol_vehicule", type = "couverture",
       titre = "Omnium : vol du véhicule",
       texte = "Sont garantis le vol, la tentative de vol et le vandalisme du véhicule assuré lorsqu'il était verrouillé et que les clés n'étaient pas laissées dans le véhicule. Le dépôt d'une plainte auprès de la police est obligatoire. Les dégradations causées par la tentative de vol sont indemnisées."),
  list(id = "AUTO-VOL-X", produit = "AUTO", garantie = "vol_vehicule", type = "exclusion",
       titre = "Vol : exclusions",
       texte = "Ne sont pas garantis le vol commis lorsque le véhicule n'était pas verrouillé ou que les clés se trouvaient sur ou dans le véhicule, ainsi que le vol d'objets personnels, bagages, ordinateurs ou autoradio non fixé laissés dans l'habitacle."),
  list(id = "AUTO-GLA-C", produit = "AUTO", garantie = "bris_de_glace_auto", type = "couverture",
       titre = "Bris de glace automobile",
       texte = "Le bris du pare-brise, des vitres latérales et de la lunette arrière est garanti sans franchise lorsque la vitre est réparée et avec franchise réduite en cas de remplacement, quelle que soit la cause (impact de gravillon, vandalisme, éclatement)."),
  list(id = "AUTO-NAT-C", produit = "AUTO", garantie = "evenements_naturels_auto", type = "couverture",
       titre = "Omnium : incendie et forces de la nature",
       texte = "Sont garantis les dommages au véhicule causés par l'incendie, l'explosion, la foudre, la tempête, la grêle, l'inondation, la chute d'arbres ou de pierres et l'avalanche, ainsi que les dommages survenus à l'occasion de ces événements."),
  list(id = "AUTO-ASS-C", produit = "AUTO", garantie = "assistance", type = "couverture",
       titre = "Assistance : dépannage et remorquage",
       texte = "En cas de panne, de crevaison, de batterie déchargée, d'accident ou de tentative de vol rendant le véhicule inutilisable, l'assistance organise et prend en charge le dépannage sur place ou le remorquage jusqu'au garage le plus proche, 24 heures sur 24, dans le pays de résidence et à l'étranger."),
  list(id = "AUTO-ASS-X", produit = "AUTO", garantie = "assistance", type = "exclusion",
       titre = "Assistance : exclusions",
       texte = "L'assistance n'intervient pas pour les pannes sèches, les erreurs de carburant, la perte ou l'oubli de clés, ni pour le coût des pièces, du carburant ou des réparations, qui restent à la charge de l'assuré."),
  list(id = "AUTO-USA-X", produit = "AUTO", garantie = "usage_non_declare", type = "exclusion",
       titre = "Usage professionnel non déclaré",
       texte = "Sont exclus les sinistres survenus lorsque le véhicule est utilisé pour le transport rémunéré de personnes ou de marchandises (taxi, VTC, livraison de repas ou de colis) ou pour tout usage professionnel non déclaré aux conditions particulières."),
  list(id = "AUTO-PTO", produit = "AUTO", garantie = "perte_totale", type = "couverture",
       titre = "Perte totale",
       texte = "Lorsque le véhicule est déclaré irréparable ou que le coût des réparations dépasse la valeur vénale, l'indemnité correspond à la valeur vénale à dire d'expert immédiatement avant le sinistre, sous déduction de la franchise et de la valeur de l'épave."),
  list(id = "AUTO-TNI", produit = "AUTO", garantie = "tiers_non_identifie", type = "conditionnelle",
       titre = "Dommages causés par un tiers non identifié (stationnement)",
       texte = "Les dommages causés à un véhicule en stationnement par un tiers non identifié sont garantis uniquement si l'assuré a déposé plainte dans les 24 heures et fournit un élément de preuve (témoin, vidéosurveillance, constat). À défaut, le dossier est suspendu et le dommage reste à la charge de l'assuré."),
  list(id = "AUTO-FRA", produit = "AUTO", garantie = "franchise", type = "franchise",
       titre = "Franchise automobile",
       texte = "Une franchise omnium de 375 euros est appliquée par sinistre, portée à 750 euros pour les conducteurs de moins de 25 ans. Aucune franchise n'est appliquée à la responsabilité civile."),
  list(id = "AUTO-DEC", produit = "AUTO", garantie = "declaration", type = "procedure",
       titre = "Déclaration d'accident",
       texte = "Tout accident doit être déclaré dans les 8 jours à l'aide du constat européen d'accident dûment complété et signé. En cas de blessés, la déclaration est immédiate. Le conducteur ne reconnaît pas sa responsabilité et ne prend aucun engagement vis-à-vis du tiers.")
)

# Pour chaque clause : fourchette de montants (lo, hi) et phrases-types de déclaration
SCENARIOS <- list(
  `HAB-INC-C` = list(lo = 3000, hi = 60000,
    textes = c(
      "Hier soir un incendie s'est déclaré dans la cuisine, les pompiers sont intervenus et la pièce est entièrement noircie par la fumée.",
      "La foudre est tombée sur la maison pendant l'orage et a mis le feu à la toiture du garage.",
      "Une friteuse a pris feu, les flammes se sont propagées aux meubles du salon avant que les pompiers n'éteignent tout.",
      "Court-circuit dans le tableau électrique qui a enflammé la cave, nous avons de la suie et de l'eau des pompiers partout."
    )),
  `HAB-INC-X` = list(lo = 200, hi = 2500,
    textes = c(
      "J'ai laissé tomber de la cendre de cigarette sur le canapé, il y a un grand trou brûlé mais il n'y a pas eu de flammes.",
      "Mon fer à repasser est resté posé sur la table, la nappe et le plateau sont brûlés.",
      "Mon four a surchauffé et il est mort, ça sentait le brûlé à l'intérieur mais rien n'a pris feu.",
      "Ma cigarette a roussi le tapis du salon, il y a une marque de brûlure."
    )),
  `HAB-EAU-C` = list(lo = 500, hi = 15000,
    textes = c(
      "Un tuyau sous l'évier a éclaté cette nuit et toute la cuisine est inondée, le parquet gonfle.",
      "Mon lave-linge a débordé brutalement, l'eau s'est répandue dans la salle de bain et chez la voisine du dessous.",
      "Rupture de canalisation dans le mur ce matin, de l'eau partout dans le couloir, un plombier est venu en urgence.",
      "Le chauffe-eau a lâché d'un coup et a inondé la buanderie."
    )),
  `HAB-EAU-X` = list(lo = 300, hi = 6000,
    textes = c(
      "Depuis plusieurs mois il y a une fuite lente sous la baignoire, le plafond du dessous est taché et moisi.",
      "De l'humidité et des moisissures s'étendent dans la chambre depuis l'hiver, probablement de la condensation et un joint usé.",
      "Le robinet goutte depuis longtemps, je viens de voir que le meuble en dessous est complètement pourri.",
      "Infiltration progressive par le mur de la salle de bain, la peinture cloque depuis des semaines."
    )),
  `HAB-EAU-X2` = list(lo = 500, hi = 8000,
    textes = c(
      "Quand il pleut l'eau passe à travers la toiture mal entretenue, des tuiles manquent depuis un moment, le plafond du grenier est mouillé.",
      "La nappe phréatique est montée et la cave est pleine d'eau, sans orage ni rivière en crue.",
      "Les gouttières bouchées depuis des années ont fait pénétrer l'eau dans la façade et dans le salon."
    )),
  `HAB-CAT-C` = list(lo = 2000, hi = 40000,
    textes = c(
      "La rivière a débordé après des pluies exceptionnelles et la cave et le rez-de-chaussée sont sous l'eau.",
      "Un glissement de terrain a fissuré le mur du jardin et la terrasse s'est affaissée.",
      "Inondation dans tout le quartier, l'eau est montée de 40 cm dans la maison, la commune parle de calamité.",
      "Petit tremblement de terre ressenti ici, des fissures sont apparues dans plusieurs murs."
    )),
  `HAB-VOL-C` = list(lo = 600, hi = 12000,
    textes = c(
      "Cambriolage cette nuit, la porte d'entrée a été forcée, ils ont pris l'ordinateur et la télévision, j'ai porté plainte ce matin à la police.",
      "Les voleurs sont passés par la fenêtre de la cuisine qu'ils ont fracturée, console et appareil photo volés, plainte déposée.",
      "En rentrant on a vu la serrure fracturée, les tiroirs retournés, le téléviseur et le portable ont disparu, procès-verbal de police établi.",
      "Effraction avec un pied-de-biche sur la porte du garage et vol des outils, un PV a été fait."
    )),
  `HAB-VOL-X` = list(lo = 200, hi = 4000,
    textes = c(
      "On a volé mon vélo dans le jardin pendant la journée, il était posé contre le mur sans cadenas.",
      "La porte n'était pas fermée à clé, quelqu'un est entré et a pris mon sac et ma montre.",
      "Mon fils a pris de l'argent dans mon portefeuille à la maison, c'est un vol.",
      "Ma fenêtre était ouverte, personne n'a rien forcé, mais mon portable a disparu."
    )),
  `HAB-VOL-P` = list(lo = 300, hi = 5000,
    textes = c(
      "Je pense qu'on m'a volé des affaires pendant mon absence, je ne suis pas encore allé à la police, je ne sais pas exactement ce qui manque.",
      "Cambriolage constaté, je n'ai fait aucune déclaration à la police et je n'ai pas la liste complète des objets.",
      "Des objets ont disparu de la maison, la porte a l'air forcée, mais je n'ai pas encore déposé de plainte."
    )),
  `HAB-VAL-L` = list(lo = 6000, hi = 30000,
    textes = c(
      "Cambriolage avec effraction, ils ont volé ma collection de bijoux et deux tableaux de grande valeur, plainte déposée.",
      "Vol de montres de luxe et d'argenterie lors d'un cambriolage, porte fracturée, PV fait.",
      "Les cambrioleurs ont pris tous mes bijoux de famille et des œuvres d'art, plainte à la police."
    )),
  `HAB-TEM-C` = list(lo = 400, hi = 12000,
    textes = c(
      "Pendant la tempête de cette nuit le vent a arraché des tuiles et une partie de la toiture est tombée.",
      "Une grosse branche tombée par grand vent a défoncé la véranda.",
      "La grêle a cassé les plaques de la toiture et les velux, tout est percé.",
      "Le poids de la neige a fait s'effondrer l'auvent de la maison."
    )),
  `HAB-TEM-X` = list(lo = 150, hi = 3000,
    textes = c(
      "La tempête a renversé la clôture du jardin et abîmé la serre.",
      "Le vent a arraché la bâche et emporté l'abri de jardin en bois qui n'était pas ancré.",
      "Ma vieille remise délabrée s'est effondrée au vent, elle tenait à peine debout.",
      "Le parasol et le trampoline ont été emportés par la tempête."
    )),
  `HAB-GLA-C` = list(lo = 150, hi = 1500,
    textes = c(
      "Un ballon a brisé la baie vitrée du salon.",
      "La vitre de la porte-fenêtre s'est fendue d'un coup à cause d'un choc thermique.",
      "Le miroir fixé dans l'entrée s'est fendu quand la porte a claqué.",
      "Mon fils a cassé la fenêtre de la chambre en jouant."
    )),
  `HAB-GLA-X` = list(lo = 50, hi = 600,
    textes = c(
      "Il y a des rayures sur la vitre de ma douche et une ébréchure sur le bord.",
      "La vitre était déjà fêlée avant mon emménagement et la fissure s'est agrandie.",
      "Pendant les travaux de rénovation l'ouvrier a cassé la fenêtre.",
      "Le verre de la table basse mobile est rayé."
    )),
  `HAB-RC-C` = list(lo = 200, hi = 10000,
    textes = c(
      "Mon fils a cassé la voiture du voisin en jouant au ballon, il demande réparation.",
      "Mon chien a mordu le facteur qui réclame une indemnisation.",
      "Un pot de fleurs est tombé de mon balcon sur la voiture d'un passant.",
      "En faisant des travaux j'ai fait couler de l'eau chez le voisin du dessous par ma faute, il réclame ses réparations."
    )),
  `HAB-RC-X` = list(lo = 300, hi = 9000,
    textes = c(
      "Ma sœur qui habite chez moi est tombée dans l'escalier et veut être indemnisée.",
      "J'ai endommagé la voiture d'un ami avec ma moto.",
      "Dans le cadre de mon activité de consultant à domicile, un client est tombé chez moi.",
      "J'ai cassé volontairement le téléphone de mon voisin lors d'une dispute."
    )),
  `AUTO-RC-C` = list(lo = 500, hi = 30000,
    textes = c(
      "Accident ce matin, j'ai percuté l'arrière d'une voiture arrêtée au feu rouge, constat amiable rempli, le conducteur adverse réclame ses dégâts.",
      "En manœuvrant sur le parking j'ai touché le pare-chocs d'une autre voiture, elle veut une indemnisation.",
      "J'ai grillé la priorité à un carrefour et heurté une moto, le motard se plaint de douleurs."
    )),
  `AUTO-RC-X` = list(lo = 1500, hi = 40000,
    textes = c(
      "J'ai eu un accident, le test d'alcool de la police était positif, 0,9 g par litre, la voiture adverse est très abîmée.",
      "Accident en roulant sans permis valable, mon permis était suspendu, l'autre véhicule est endommagé.",
      "Après une soirée arrosée j'ai embouti une voiture en stationnement, la police m'a contrôlé.",
      "Contrôle positif au cannabis après le choc avec l'autre automobiliste."
    )),
  `AUTO-COL-C` = list(lo = 800, hi = 15000,
    textes = c(
      "Je suis sorti de la route sous la pluie et j'ai heurté un muret, l'avant de ma voiture est enfoncé.",
      "Collision avec un chevreuil la nuit dernière, capot et phare cassés.",
      "Ma voiture a fait un tonneau dans le fossé, plus de rétroviseur ni de portière.",
      "En reculant dans mon garage j'ai accroché le pilier, l'aile arrière est enfoncée."
    )),
  `AUTO-COL-X` = list(lo = 200, hi = 4000,
    textes = c(
      "Ma voiture ne démarre plus, la boîte de vitesses est morte, l'embrayage est usé.",
      "Le moteur a lâché, joint de culasse, je veux un remboursement.",
      "J'ai crevé deux pneus, je demande le remplacement.",
      "Accident pendant un rallye amateur organisé sur circuit, la voiture est endommagée."
    )),
  `AUTO-VOL-C` = list(lo = 3000, hi = 35000,
    textes = c(
      "Ma voiture a disparu de la rue pendant la nuit, elle était fermée à clé, j'ai porté plainte.",
      "Quelqu'un a forcé la portière et fait démarrer la voiture, retrouvée brûlée, plainte faite.",
      "Tentative de vol : le neiman et le barillet sont arrachés, la voiture n'a pas démarré, plainte déposée."
    )),
  `AUTO-VOL-X` = list(lo = 150, hi = 3000,
    textes = c(
      "On m'a volé mon sac et mon ordinateur portable laissés sur le siège passager dans la voiture.",
      "J'ai laissé les clés sur le contact quelques minutes devant la boulangerie et la voiture a été volée.",
      "La voiture n'était pas verrouillée devant chez moi, des affaires et l'autoradio ont été pris."
    )),
  `AUTO-GLA-C` = list(lo = 80, hi = 900,
    textes = c(
      "Un gravillon a fissuré mon pare-brise sur l'autoroute.",
      "Le pare-brise est étoilé après un impact de caillou, je veux le faire réparer.",
      "La lunette arrière a éclaté d'un coup."
    )),
  `AUTO-NAT-C` = list(lo = 500, hi = 12000,
    textes = c(
      "La grêle a bosselé le toit et le capot de ma voiture pendant l'orage.",
      "Un arbre est tombé sur ma voiture pendant la tempête.",
      "Le véhicule a pris feu sur le parking, les pompiers sont intervenus.",
      "Ma voiture est restée coincée dans une rue inondée, l'eau est montée jusqu'aux sièges."
    )),
  `AUTO-ASS-C` = list(lo = 80, hi = 400,
    textes = c(
      "Panne de batterie ce matin sur le parking du bureau, j'ai besoin d'un dépannage.",
      "Crevaison sur la route, je demande un remorquage jusqu'au garage.",
      "La voiture s'est arrêtée à 20 km de chez moi, panne moteur, besoin d'un remorquage."
    )),
  `AUTO-ASS-X` = list(lo = 80, hi = 600,
    textes = c(
      "Je me suis trompé de carburant, j'ai mis de l'essence dans un diesel, il faut vidanger le réservoir.",
      "Panne sèche sur l'autoroute, je demande qu'on m'apporte du carburant.",
      "Erreur de plein, du gasoil dans un moteur essence, la voiture est en panne et il faut la remorquer et vidanger."
    )),
  `AUTO-USA-X` = list(lo = 800, hi = 12000,
    textes = c(
      "J'ai eu un accrochage pendant mes livraisons de repas pour une plateforme, la voiture est endommagée.",
      "Collision alors que je faisais le taxi à titre d'indépendant, pare-chocs défoncé.",
      "Accident pendant un déplacement professionnel avec transport de marchandises payantes, l'avant est abîmé."
    )),
  `AUTO-PTO` = list(lo = 6000, hi = 40000,
    textes = c(
      "Après l'accident l'expert dit que la voiture est irréparable et bonne pour l'épave, je demande l'indemnisation de sa valeur.",
      "Mon véhicule a été déclaré perte totale par le garage, que faut-il faire pour être remboursé ?",
      "Voiture économiquement irréparable après un choc, le garage parle de perte totale."
    )),
  `AUTO-TNI` = list(lo = 300, hi = 4000,
    textes = c(
      "Je suis revenu à ma voiture garée et il y avait une grosse rayure et un rétroviseur arraché, personne n'a laissé de mot.",
      "Quelqu'un a embouti ma voiture stationnée dans la rue et est parti sans laisser de coordonnées, je n'ai pas encore fait de plainte.",
      "Délit de fuite sur le parking du supermarché, aucun témoin, pas de caméra, pas encore de plainte."
    ))
)

OPENERS <- c(
  "Bonjour,",
  "Madame, Monsieur,",
  "Bonjour, je vous écris au sujet de mon contrat n° {ct}.",
  "Bonsoir,",
  "Re-bonjour,"
)

AMOUNT_TEMPLATES <- c(
  "Le devis s'élève à {a}.",
  "Dégâts estimés à {a}.",
  "Premier chiffrage : {a}.",
  "Coût approximatif : {a}.",
  "On m'a annoncé {a}."
)

NOISE <- c(
  "Mon contrat est chez vous depuis 2019.",
  "Je suis joignable après 17h au 0470 12 34 56.",
  "C'est vraiment très ennuyeux en ce moment.",
  "Mon numéro de contrat est {ct}.",
  "Je suis client chez vous depuis des années.",
  "Je travaille à temps partiel.",
  "Pouvez-vous me dire comment procéder ?",
  "Merci de revenir vers moi rapidement.",
  "Cordialement."
)

INJURY <- c(
  "Il y a un blessé léger, transporté à l'hôpital.",
  "Une ambulance est venue chercher le conducteur adverse."
)

UNINHABITABLE <- c(
  "La maison est inhabitable pour le moment."
)

DELAY_TEMPLATES <- c(
  "Je déclare le sinistre {n} jours après les faits.",
  "Les faits datent d'il y a {n} jours."
)

JUSTIF <- "J'ai les factures et des photos."

# Même structure que l'ancien JSON, pour R/gen_data.R
src <- list(clauses = CLAUSES, scenarios = SCENARIOS, open = OPENERS, amt_t = AMOUNT_TEMPLATES, noise = NOISE,
            inj = INJURY, inh = UNINHABITABLE, delay = DELAY_TEMPLATES, justif = JUSTIF)
