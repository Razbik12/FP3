package cleaner.ui

// Разделы главного меню. Порядок объявлений задаёт их номера.
enum Section(val title: String):
  case Roots extends Section("Точки поиска")
  case Search extends Section("Поиск и результаты")
  case Quarantine extends Section("Карантин")
  case Service extends Section("История и настройки")

// Пункты меню. Каждый пункт принадлежит одному разделу.
enum Command(val section: Section, val title: String):
  // действия с точками поиска
  case ShowRoots extends Command(Section.Roots, "Посмотреть точки")
  case AddRoot extends Command(Section.Roots, "Добавить точку")
  case EditRoot extends Command(Section.Roots, "Изменить точку")
  case RemoveRoot extends Command(Section.Roots, "Удалить точку")
  // действия с поиском и найденными объектами
  case Profiles extends Command(Section.Search, "Посмотреть профили")
  case Scan extends Command(Section.Search, "Начать поиск")
  case Results extends Command(Section.Search, "Посмотреть результаты")
  case Details extends Command(Section.Search, "Подробнее об объекте")
  case Select extends Command(Section.Search, "Выбрать объекты")
  case Move extends Command(Section.Search, "Поместить выбранные объекты в карантин")
  // действия с уже перемещёнными объектами
  case ShowEntries extends Command(Section.Quarantine, "Посмотреть карантин")
  case Restore extends Command(Section.Quarantine, "Восстановить объект")
  case Extend extends Command(Section.Quarantine, "Продлить срок хранения")
  case Purge extends Command(Section.Quarantine, "Окончательно удалить выбранные записи")
  case Expired extends Command(Section.Quarantine, "Просроченные записи")
  // история, отчёт и перезагрузка настроек
  case History extends Command(Section.Service, "Посмотреть историю")
  case Report extends Command(Section.Service, "Сохранить отчёт")
  case Reload extends Command(Section.Service, "Перезагрузить настройки")

// Как разделить результаты поиска на группы.
enum Group:
  case Root
  case Category
  case Rule

// Как упорядочить файлы внутри группы.
enum Sort:
  case Size
  case Age
  case Category
  case Path

// Действия при занятом пути восстановления.
enum Conflict:
  case Name
  case Folder
  case Replace
  case Cancel

// Действия с просроченными записями.
enum ExpiredAction:
  case ListEntries
  case DeleteAll
  case DeleteIds
  case Extend
  case Keep
